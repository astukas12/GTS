# ============================================================================
# UNIVERSAL SPORT CONFIGURATION SYSTEM
# Golden Ticket Sims
# ============================================================================

# Golf showdown detection: Event tab cell `Showdown` ("flex" / "captain") AND a
# Player tab carrying SDSalary. Both are needed, so a classic golf sheet (no such
# cell, no SDSalary) never detects as showdown.
golf_showdown_detect <- function(sheets, file_path, mode) {
  if (is.null(file_path) || !all(c("Player", "Event", "DKPts") %in% sheets)) return(FALSE)
  ev <- tryCatch(suppressMessages(readxl::read_excel(file_path, sheet = "Event", n_max = 1)),
                 error = function(e) NULL)
  if (is.null(ev) || !"Showdown" %in% names(ev)) return(FALSE)
  if (!identical(tolower(trimws(as.character(ev$Showdown[1]))), mode)) return(FALSE)
  pl <- tryCatch(suppressMessages(readxl::read_excel(file_path, sheet = "Player", n_max = 1)),
                 error = function(e) NULL)
  !is.null(pl) && "SDSalary" %in% names(pl)
}

SPORT_CONFIGS <- list(

  # ==========================================================================
  # NASCAR
  # ==========================================================================
  NASCAR = list(
    sport_name         = "NASCAR",
    sport_display_name = "NASCAR",
    player_label       = "Driver",
    player_label_plural = "Drivers",
    
    detection = list(
      required_sheets   = c("Race_Weights", "Race_Profiles"),
      required_columns  = c("Starting", "team", "car"),   # lowercase as they appear in the Excel file
      min_sheet_matches = 2,
      min_column_matches = 2
    ),
    
    platforms          = c("DK", "FD"),
    roster_sizes       = list(DK = 6, FD = 5),
    salary_caps        = list(DK = 50000, FD = 50000),
    optimization_modes = list(DK = "combinatorial", FD = "combinatorial"),  # greedy per-sim, no LP
    max_lineups        = 5000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn"
    ),
    
    custom_metrics = list(
      list(name = "CumulativeStarting",    source = "Starting", calculation = "sum",  label = "Total Start", decimals = 0),
      list(name = "GeometricMeanStarting", source = "Starting", calculation = "mean", label = "Avg Start",   decimals = 1)
    ),
    
    metadata_columns = list(
      list(name = "Starting", label = "Start Pos", type = "numeric", display = TRUE, filter = TRUE),
      list(name = "Team",     label = "Team",      type = "text",    display = TRUE, filter = FALSE),
      list(name = "Car",      label = "Car #",     type = "text",    display = TRUE, filter = FALSE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.1),
        list(name = "Top5",  label = "Top 5", step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list(
        list(name = "Salary",    label = "Salary (K)",  column = "TotalSalary",           step = 0.1, format = "salary_k"),
        list(name = "AvgOwn",    label = "Avg Own",     column = "AvgOwn",                step = 0.1, format = "decimal"),
        list(name = "TotalStart",label = "Total Start", column = "CumulativeStarting",    step = 1,   format = "number"),
        list(name = "AvgStart",  label = "Avg Start",   column = "AvgStart",              step = 0.1, format = "decimal")
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID",  ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID",  name = "FDName", ownership = "FDOwn", score = "FDScore")
    ),
    
    download_formats = list(DK = "{Name} ({DKID})", FD = "{FDID}:{FDName}"),
    
    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      required_sheets = c("Driver", "Race_Weights", "Race_Profiles"),
      player_sheet    = "Driver",
      required_columns = list(
        base     = c("Name"),
        DK       = c("DKSalary", "DKID", "DKOwn"),
        FD       = c("FDSalary", "FDID", "FDName", "FDOwn"),
        metadata = c("Starting", "Team", "Car")
      )
    ),
    
    simulation = list(
      function_name = "run_nascar_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),   # FDScore present only when has_fd=TRUE
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn",
                        "Starting", "Team", "Car")             # FD columns validated at runtime via has_fd
      )
    ),
    
    lineup_metrics_function = "calculate_nascar_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    dk_export_slots = list(
      DK = c("D", "D", "D", "D", "D", "D"),
      FD = c("D", "D", "D", "D", "D")
    )
  ),
  
  
  # ==========================================================================
  # MMA
  # ==========================================================================
  MMA = list(
    sport_name         = "MMA",
    sport_display_name = "MMA",
    player_label       = "Fighter",
    player_label_plural = "Fighters",
    
    detection = list(
      required_sheets   = c("Fights", "Scores"),
      required_columns  = NULL,
      min_sheet_matches = 2,
      min_column_matches = 0
    ),
    
    platforms    = c("DK", "FD", "SD"),
    roster_sizes = list(DK = 6, FD = 6, SD = 6),
    salary_caps  = list(DK = 50000, FD = 100, SD = 50000),
    # Small player pool: greedy optimal per sim, dedupe → ranked by Top1Count
    # SD: full enumeration + winning-script rank, same switch as NFL/CFB/soccer
    # showdown (find_optimal_lineups_enum_captain) -- MMA SD is ~26 fighters,
    # cheap and exact to enumerate exhaustively vs. the old per-sim greedy fill.
    optimization_modes = list(DK = "combinatorial", FD = "combinatorial_mvp", SD = "enum_captain"),
    # Pool cutoff validated at ~3,000 (cov80) via contest-portfolio backtest:
    # random-draw finish degrades monotonically as the pool grows past ~3,000
    # on both DK Classic and SD. Down from 5,000. (SD's enum_keep is wired to
    # this same max_lineups value in app.R's showdown branch.)
    max_lineups        = 3000,
    # MMA CLASSIC only (20 Nov 2026, mma_selection.R): Phase 1 keeps every lineup that was optimal in some sim (up to dk_candidate_lineups, ~13-25k
    # at 50k sims), then the top dk_pool_size by P99 ceiling become the pool that Phase 2/3 score. max_lineups above still drives MMA showdown
    # (enum_keep) and FD, which are unchanged. dk_pool_size: 8,000-12,000 was the sweet spot in the pool-size test.
    dk_candidate_lineups = 40000,
    dk_pool_size         = 10000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn",
      "TotalEW", "Win6Pct", "Win5PlusPct"
    ),
    
    custom_metrics = list(
      list(name = "TotalEW",     source_column = "TotalEW",     calculation = "custom", label = "Total EW",  display_name = "Total EW",  decimals = 2, format = "decimal"),
      list(name = "Win6Pct",     source_column = "Win6Pct",     calculation = "custom", label = "Win 6 %",   display_name = "Win 6 %",   decimals = 1, format = "percentage"),
      list(name = "Win5PlusPct", source_column = "Win5PlusPct", calculation = "custom", label = "Win 5+ %",  display_name = "Win 5+ %",  decimals = 1, format = "percentage")
    ),
    
    metadata_columns = list(
      list(name = "WinProb", label = "Win Prob", type = "numeric", display = TRUE, filter = FALSE),
      list(name = "Opponent", label = "Opponent", type = "text",    display = TRUE, filter = FALSE)
    ),
    
    lineup_metrics_function = "calculate_mma_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    dk_export_slots = list(
      DK = c("F", "F", "F", "F", "F", "F"),
      FD = c("MVP", "FLEX", "FLEX", "FLEX", "FLEX", "FLEX"),
      SD = c("CPT", "UTIL", "UTIL", "UTIL", "UTIL", "UTIL")
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.1),
        list(name = "Top5",  label = "Top 5", step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list(
        list(name = "Salary",   label = "Salary (K)", column = "TotalSalary",            step = 0.1, format = "salary_k"),
        list(name = "AvgOwn",   label = "Avg Own",    column = "AvgOwn",                step = 0.1, format = "decimal")
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore",
                has_mvp = TRUE, mvp_multiplier = 1.5, mvp_salary_multiplier = 1.0),
      # SD = DK Showdown: uses DK scoring and salaries, captain mode (1.5x)
      SD = list(salary = "SDSalary", id = "SDID", cpt_id = "CPTID",
                ownership = "DKOwn", score = "DKScore", cpt_multiplier = 1.5,
                platform_label = "DK Showdown")
    ),
    
    download_formats = list(
      DK     = "{Name} ({DKID})",
      FD     = "{FDID}:{Name}",
      SD     = "{Name} ({SDID})",      # Showdown utility slot
      SD_CPT = "{Name} ({CPTID})"      # Showdown captain slot
    ),
    
    input_file = list(
      type            = "excel",
      required_sheets = c("Fights", "Scores"),
      player_sheet    = "Fights",
      required_columns = list(
        base = c("Name", "Opponent"),
        DK   = c("DKSalary", "DKID", "DKOwn"),
        FD   = c("FDSalary", "FDID", "FDOwn"),
        SD   = c("CPTID", "SDID", "SDSal")
      )
    ),
    
    simulation = list(
      function_name = "run_mma_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore"),
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn",
                        "FDSalary", "FDID", "FDOwn",
                        "CPTID", "SDID", "SDSalary")
      )
    ),
    
    showdown = list(
      enabled           = TRUE,
      captain_multiplier = 1.5,
      captain_salary_multiplier = 1.5,
      roster_structure  = list(captain_slots = 1, utility_slots = 5)
    )
  ),


  # ==========================================================================
  # TENNIS SHOWDOWN (DK "Short Slate": CPT / A-CPT / P, 3 players)
  # --------------------------------------------------------------------------
  # NOT a platform on TENNIS -- the roster shape is fundamentally different
  # (3 slots, 2 distinct captain tiers) from Classic's 6 flat "P" slots, so
  # folding it into TENNIS would mean branching on structure everywhere
  # downstream. Must be listed BEFORE plain TENNIS: detect_sport()'s
  # column-only fallback returns the first sport whose required_columns match,
  # and a showdown sheet satisfies both this entry's 4-column check and
  # TENNIS's 3-column one.
  #
  # DK prices each slot with its OWN draftableId salary (not a clean multiple
  # of the base one -- confirmed off a live pull, ratios cluster near
  # 1.50x/1.25x but drift a few dollars per player from DK's rounding), so the
  # sheet carries three salary/ID pairs per player instead of one. Engine
  # (tennis_engine.R) is UNCHANGED -- same per-player simulated DK-score
  # distributions as Classic; the multipliers apply only when scoring a
  # lineup, in find_optimal_lineups_enum_tennis_captain.
  # ==========================================================================
  # DK "Cup" match play (game type 129): 1 CPT at 1.5x points AND 1.5x salary,
  # plus 5 golfers, $50,000, 24 players over one team event. Unlike a normal
  # showdown, DK allows all six from one side, so this config deliberately
  # carries the side as `Side` (never `Team`) -- drop_single_team_sd() keys on
  # `Team` and would otherwise throw away legal six-American rosters.
  #
  # The input is a .rds DRAWS file, not a workbook: the match-play modelling
  # (pairings, keep rates, match odds, Data Golf skill) runs upstream in
  # GTS/Golf/PresidentsCup and ships one simulated week per row. See
  # presidents_cup_engine.R.
  PRESIDENTS_CUP = list(
    sport_name         = "PRESIDENTS_CUP",
    sport_display_name = "Presidents Cup",
    player_label       = "Golfer",
    player_label_plural = "Golfers",

    detection = list(
      required_sheets   = c("players", "thursday", "settings"),
      required_columns  = NULL,
      min_sheet_matches = 3,
      min_column_matches = 0
    ),

    input_file = list(
      load_all_sheets = TRUE,
      player_sheet    = "players"
    ),

    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),

    optimization_modes = list(DK = "enum_captain"),
    max_lineups  = 5000,
    enum_win_pct = 0.01,
    # 10,000, the same pool the other showdown sports keep. It also gates the
    # auto-widen fallback in find_optimal_lineups_enum_captain, which re-runs at
    # floor 0.75 when M < 2 * enum_keep: at 50,000 that fired every time and
    # silently put the band back to $44,000, which is how a 331,081-lineup pool
    # reached the winning-script sweep and killed a worker. With the 0.97 band
    # leaving 70,961 lineups, 10,000 clears that test with room to spare.
    enum_keep    = 10000L,
    # Tighter than the showdown default of 0.88. With 24 golfers and six slots
    # there is no reason to leave $6,000 unspent in a Cup, and the band drives
    # everything downstream: $44,000 leaves 331,081 legal lineups, $48,500
    # leaves 70,961. The wide band sent a 331k-lineup sweep into the
    # winning-script phase and a PSOCK worker died serialising it.
    enum_salary_floor_frac = 0.97,
    default_n_sims = 25000L,

    showdown_config = list(
      DK = list(enabled = TRUE, mode = "captain", captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5)
    ),

    # No cash games for this one. The double-up simulator builds a field from
    # projected ownership, and a one-off team event has neither an ownership
    # projection nor a public projection set to derive one from -- a field made
    # up out of nothing would give a confident cash line that means nothing.
    cash_games = list(enabled = FALSE),

    simulation = list(
      function_name = "run_presidents_cup_simulation",
      requires_historical_data = FALSE,
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn", "Side")
      )
    ),

    standard_metrics = c("WinRate", "Top1Pct", "Top5Pct", "Top10Pct", "Top20Pct",
                         "AvgScore", "TotalSalary", "AvgOwn"),

    custom_metrics = list(),

    metadata_columns = list(
      list(name = "Side",      label = "Side",    type = "text",    display = TRUE, filter = TRUE),
      list(name = "E_Matches", label = "E Match", type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    )
  ),

  TENNIS_SHOWDOWN = list(
    sport_name         = "TENNIS_SHOWDOWN",
    sport_display_name = "Tennis Showdown",
    player_label       = "Player",
    player_label_plural = "Players",

    detection = list(
      required_sheets   = NULL,
      required_columns  = c("Surface", "Tour", "BO", "ACPTID"),
      min_sheet_matches = 0,
      min_column_matches = 4
    ),

    platforms    = c("DK"),
    roster_sizes = list(DK = 3),
    salary_caps  = list(DK = 50000),

    optimization_modes = list(DK = "enum_tennis_captain"),
    # Short slate pools are small (one day's contests, ~10-30 players) --
    # enumerate every legal lineup exactly rather than sampling, per the W4
    # design. enum_keep is generous headroom, not a real cutoff at this pool
    # size (see find_optimal_lineups_enum_tennis_captain).
    max_lineups  = 50000,
    enum_win_pct = 0.01,
    enum_keep    = 50000L,
    default_n_sims = 25000L,

    showdown_config = list(
      DK = list(enabled = TRUE, mode = "tennis_captain",
                captain_multiplier = 1.5, acpt_multiplier = 1.25,
                # Salary multipliers are NOT used to derive CPT/A-CPT salary --
                # the sheet's own CPTSalary/ACPTSalary columns are DK's real
                # per-slot prices. Kept here only for display/reference.
                captain_salary_multiplier = 1.5, acpt_salary_multiplier = 1.25)
    ),

    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn"
    ),

    custom_metrics = list(),

    metadata_columns = list(
      list(name = "Match",    label = "Match",    type = "text", display = TRUE, filter = FALSE),
      list(name = "Opponent", label = "Opponent", type = "text", display = TRUE, filter = FALSE),
      list(name = "Surface",  label = "Surface",  type = "text", display = TRUE, filter = TRUE),
      list(name = "Tour",     label = "Tour",     type = "text", display = TRUE, filter = TRUE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore",
                cpt_id = "CPTID", cpt_salary = "CPTSalary", cpt_multiplier = 1.5,
                acpt_id = "ACPTID", acpt_salary = "ACPTSalary", acpt_multiplier = 1.25,
                platform_label = "DK Tennis Showdown")
    ),

    download_formats = list(DK = "{Name} ({DKID})"),

    input_file = list(
      type            = "excel",
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(
        base = c("Name", "CPTSalary", "CPTID", "ACPTSalary", "ACPTID",
                "Salary", "ID", "Own", "Game Info", "ML", "SS", "Surface", "Tour", "BO"),
        DK   = c("CPTSalary", "CPTID", "ACPTSalary", "ACPTID", "Salary", "ID", "Own")
      )
    ),

    simulation = list(
      function_name          = "run_tennis_engine",
      requires_historical_data = TRUE,
      historical_data_file   = "tennis_clean_database.xlsx",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn", "Match", "Opponent",
                        "CPTID", "CPTSalary", "ACPTID", "ACPTSalary")
      )
    ),

    # No lineup_metrics_function: calculate_tennis_lineup_metrics keys off
    # Player[0-9] columns Classic's 6-flat-slot lineups have; showdown's
    # Captain/ACaptain/Util1 shape doesn't match, and TotalEW/Win6/Win5+ are
    # excluded from standard_metrics/custom_metrics above anyway.

    # DK bulk upload column headers (in player slot order: CPT, A-CPT, P)
    dk_export_slots = list(
      DK = c("CPT", "A-CPT", "P")
    )
  ),


  # ==========================================================================
  # TENNIS
  # ==========================================================================
  TENNIS = list(
    sport_name         = "TENNIS",
    sport_display_name = "Tennis",
    player_label       = "Player",
    player_label_plural = "Players",
    
    detection = list(
      required_sheets   = NULL,
      required_columns  = c("Surface", "Tour", "BO"),
      min_sheet_matches = 0,
      min_column_matches = 3
    ),
    
    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),
    
    max_lineups = 5000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn",
      "TotalEW", "Win6Pct", "Win5PlusPct"
    ),
    
    custom_metrics = list(
      list(name = "TotalEW",     source_column = "TotalEW",     calculation = "custom", label = "Total EW",  display_name = "Total EW",  decimals = 2, format = "decimal"),
      list(name = "Win6Pct",     source_column = "Win6Pct",     calculation = "custom", label = "Win 6 %",   display_name = "Win 6 %",   decimals = 1, format = "percentage"),
      list(name = "Win5PlusPct", source_column = "Win5PlusPct", calculation = "custom", label = "Win 5+ %",  display_name = "Win 5+ %",  decimals = 1, format = "percentage")
    ),
    
    metadata_columns = list(
      list(name = "Match",    label = "Match",    type = "text", display = TRUE, filter = FALSE),
      list(name = "Opponent", label = "Opponent", type = "text", display = TRUE, filter = FALSE),
      list(name = "Surface",  label = "Surface",  type = "text", display = TRUE, filter = TRUE),
      list(name = "Tour",     label = "Tour",     type = "text", display = TRUE, filter = TRUE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      ),
      custom_minimums = list(
        list(name = "MinTotalEW",  label = "Min Exp Wins",  column = "TotalEW",     step = 0.1, default = 0),
        list(name = "MinWin6",     label = "Min Win 6 %",   column = "Win6Pct",     step = 1,   default = 0),
        list(name = "MinWin5Plus", label = "Min Win 5+ %",  column = "Win5PlusPct", step = 1,   default = 0)
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore")
    ),
    
    download_formats = list(DK = "{Name} ({DKID})"),
    
    input_file = list(
      type            = "excel",
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(
        base = c("Name", "Salary", "ID", "Own", "Game Info", "ML", "SS", "Surface", "Tour", "BO"),
        DK   = c("Salary", "ID", "Own")
      )
    ),
    
    simulation = list(
      function_name          = "run_tennis_engine",
      requires_historical_data = TRUE,
      historical_data_file   = "tennis_clean_database.xlsx",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn", "Match", "Opponent")
      )
    ),
    
    lineup_metrics_function = "calculate_tennis_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    dk_export_slots = list(
      DK = c("P", "P", "P", "P", "P", "P")
    )
  ),
  
  
  # ==========================================================================
  # NFL 2H -- DK In-Game Showdown H2 (second half + OT only). Its own sport and
  # engine (nfl2h_engine.R); the sheet is built at halftime. Captain 1.5x.
  # ==========================================================================
  NFL_2H = list(
    sport_name         = "NFL_2H",
    sport_display_name = "NFL 2H",
    player_label       = "Player",
    player_label_plural = "Players",
    detection = list(
      custom_detect = function(sheets, file_path = NULL) all(c("h2_game", "h2_players", "h2_analogs") %in% sheets),
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),
    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),
    optimization_modes = list(DK = "enum_captain"),
    max_lineups        = 5000,
    # same first cut as full-game NFL showdown (97% of the cap), then 5,000 scored against each other on all 25k sims
    enum_salary_floor_frac = 0.97,
    enum_win_pct           = 0.01,
    enum_keep              = 5000L,
    default_n_sims         = 25000L,
    # speed (halftime): the pool is ranked on 4k sims (about 1 min; all 25k take 4+ min); Win% / Top% still use all 25k
    enum_sims_max          = 4000L,
    cash_games             = list(enabled = FALSE),
    showdown_config = list(
      DK = list(enabled = TRUE, captain_multiplier = 1.5, captain_salary_multiplier = 1.5, mode = "captain")
    ),
    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),
    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack", label = "Team Stack")
    ),
    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "2H Proj",  type = "numeric", display = TRUE, filter = FALSE),
      list(name = "DKOwn",  label = "Flex Own %", type = "numeric", display = TRUE, filter = FALSE),
      list(name = "CPTOwn", label = "CPT Own %",  type = "numeric", display = TRUE, filter = FALSE)
    ),
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", cpt_id = "DKCID",
                ownership = "DKOwn", cpt_ownership = "CPTOwn",
                score = "DKScore", cpt_multiplier = 1.5)
    ),
    download_formats = list(DK = "{Name} ({DKID})", DK_CPT = "{Name} ({DKCID})"),
    input_file = list(
      type            = "excel",
      load_all_sheets = FALSE,
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(base = c("player"))
    ),
    simulation = list(
      function_name = "run_nfl2h_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore", "FDScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKSalary")
      )
    )
  )
  ,

  # ==========================================================================
  # NFL (showdown -- one game)
  # --------------------------------------------------------------------------
  # Rebuilt on the CFB core (BUILD QUEUE part 11b, 8 Sep 2026). The old
  # InputMaker.R workbook (_Rushing / _Receiving / _Passing / Salaries /
  # Similar_Games sheets) is retired; the new sheet is GTS/NFL/R/slate_sheet.R
  # -- one tab per team carrying carry_usage + the five catch-band columns
  # (0-2 / 3-7 / 8-15 / 16-30 / 31+) plus the NFL-only dials rz_tgt_share /
  # availability, and a `game` tab whose slate_type splits
  # showdown from classic. Mirrors CFB / CFB_CLASSIC. Engine: nfl_engine.R
  # (run_nfl_simulation), reader: read_nfl_input (wired in app.R's reader_map).
  #
  # NFL_PRESEASON / NFL_PRESEASON_CLASSIC are SEPARATE sports on a different
  # engine and workbook -- untouched by this entry.
  # ==========================================================================
  NFL = list(
    sport_name         = "NFL",
    sport_display_name = "NFL",
    player_label       = "Player",
    player_label_plural = "Players",

    detection = list(
      custom_detect = function(sheets, file_path = NULL) {
        has_game <- any(tolower(sheets) == "game")
        if (!has_game || length(sheets) < 3) return(FALSE)
        gt <- sheets[tolower(sheets) == "game"][1]
        gh <- tryCatch(readxl::read_excel(file_path, sheet = gt, n_max = 1),
                       error = function(e) NULL)
        st <- if (is.null(gh) || !"slate_type" %in% names(gh)) NA_character_
              else tolower(as.character(gh$slate_type[1]))
        # Showdown wins the NFL entry; a classic sheet is NFL_CLASSIC below and
        # this entry bails on it, so order does not matter.
        if (!is.na(st) && st == "classic") return(FALSE)
        tm <- setdiff(sheets, c(sheets[tolower(sheets) == "game"], sheets[startsWith(sheets, "_")],
                                sheets[tolower(sheets) %in% c("projections", "etr")]))[1]
        cols <- tryCatch(names(readxl::read_excel(file_path, sheet = tm, n_max = 1)),
                         error = function(e) character(0))
        # An NFL team tab carries carry_usage + the five band columns AND at
        # least one NFL-only dial. CFB's banded team tab has the first two but
        # none of the third set, so a CFB sheet falls through to the CFB entry.
        "carry_usage" %in% cols &&
          all(c("0-2", "3-7", "8-15", "16-30", "31+") %in% cols) &&
          any(c("rz_tgt_share", "availability") %in% cols)
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK", "FD"),
    roster_sizes = list(DK = 6, FD = 6),
    salary_caps  = list(DK = 50000, FD = 60000),

    optimization_modes = list(DK = "enum_captain", FD = "combinatorial_mvp"),
    max_lineups        = 5000,
    # DK showdown uses enum_captain: enumerate every legal CPT+5, keep the
    # near-cap salary band, then score EVERY band lineup against EVERY sim and
    # rank by how many sims it finished in the top enum_win_pct (winning-script
    # hit count). See find_optimal_lineups_enum_captain.
    # floor 0.88 keeps the band at ~135k lineups (~5 min to score at 25k sims);
    # only ~2.6% of true per-sim optima fall below it. Loosen toward 0.83 for
    # more cheap-boom builds at the cost of runtime.
    # Tighter than the showdown default of 0.88. With 24 golfers and only six
    # slots there is no reason to leave $6,000 on the table in a Cup -- the
    # lineups that actually win all sit at $48,500+, and the wide band was
    # sending hundreds of thousands of dead rosters into Phase 1 scoring.
    enum_salary_floor_frac = 0.97,
    enum_win_pct           = 0.01,
    enum_keep              = 10000L,
    # Showdown scoring is per-sim ranking, not pool generation, so it needs far
    # fewer sims -- 25k is plenty to rank the pool; the UI defaults there when an
    # NFL showdown file loads. Bump to 50k for an occasional confirmation run.
    default_n_sims         = 25000L,

    showdown_config = list(
      DK = list(enabled = TRUE, captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5, mode = "captain"),
      FD = list(enabled = TRUE, mvp_multiplier = 1.5,
                mvp_salary_multiplier = 1.5, mode = "mvp")
    ),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack", label = "Team Stack")
    ),

    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE),
      list(name = "DKOwn",  label = "Flex Own %", type = "numeric", display = TRUE, filter = FALSE),
      list(name = "CPTOwn", label = "CPT Own %",  type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", cpt_id = "DKCID",
                ownership = "DKOwn", cpt_ownership = "CPTOwn",
                score = "DKScore", cpt_multiplier = 1.5),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore",
                has_mvp = TRUE, mvp_multiplier = 1.5, mvp_salary_multiplier = 1.5)
    ),

    download_formats = list(DK = "{Name} ({DKID})", DK_CPT = "{Name} ({DKCID})",
                            FD = "{FDID}:{Name}"),

    input_file = list(
      type            = "excel",
      load_all_sheets = FALSE,
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(base = c("player"))
    ),

    simulation = list(
      function_name = "run_nfl_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore", "FDScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKSalary", "FDID", "FDSalary")
      )
    )
  )

  ,

  # ==========================================================================
  # NFL (classic -- full multi-game slate)
  # --------------------------------------------------------------------------
  # Same workbook shape as showdown (one tab per team, a `game` tab, an
  # optional `projections` tab) but the `game` tab has ONE ROW PER GAME and
  # carries slate_type = "classic" plus start_order (kickoff rank).
  #
  # DK classic roster QB / RB / RB / WR / WR / WR / TE / FLEX / DST, $50,000.
  # FD classic is the IDENTICAL shape at $60,000 -- verified 9 Sep 2026 against
  # FanDuel's current published NFL rules: FD classic has NO kicker (kickers are
  # showdown / single-game only) and its 9th slot is DEF, not K. So one roster,
  # one optimiser, both platforms; FanDuel just names the last slot DEF on
  # upload. The README / 11b "FD swaps DST -> K" assumption was wrong.
  # FLEX takes RB/WR/TE.
  #
  # Detection: a `game` tab whose slate_type is "classic". The showdown NFL
  # entry above bails on that same string, so order does not matter.
  #
  # Part 12a wired the optimiser: mode "nfl_classic" (OptimalLineups_Core.R) is
  # an exact per-sim classic optimum under a BINDING salary cap, mirroring
  # "cfb_classic" over five positions + a fixed DST slot. app.R has NFL_CLASSIC
  # branches in run_dk_optimization / run_fd_optimization.
  # ==========================================================================
  NFL_CLASSIC = list(
    sport_name          = "NFL_CLASSIC",
    sport_display_name  = "NFL (Classic)",
    player_label        = "Player",
    player_label_plural = "Players",

    detection = list(
      custom_detect = function(sheets, file_path = NULL) {
        if (!any(tolower(sheets) == "game")) return(FALSE)
        gt <- sheets[tolower(sheets) == "game"][1]
        gh <- tryCatch(readxl::read_excel(file_path, sheet = gt, n_max = 1),
                       error = function(e) NULL)
        st <- if (is.null(gh) || !"slate_type" %in% names(gh)) NA_character_
              else tolower(as.character(gh$slate_type[1]))
        if (is.na(st) || st != "classic") return(FALSE)
        tm <- setdiff(sheets, c(sheets[tolower(sheets) == "game"], sheets[startsWith(sheets, "_")],
                                sheets[tolower(sheets) %in% c("projections", "etr")]))[1]
        cols <- tryCatch(names(readxl::read_excel(file_path, sheet = tm, n_max = 1)),
                         error = function(e) character(0))
        "carry_usage" %in% cols &&
          all(c("0-2", "3-7", "8-15", "16-30", "31+") %in% cols) &&
          any(c("rz_tgt_share", "availability") %in% cols)
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK", "FD"),
    roster_sizes = list(DK = 9, FD = 9),
    salary_caps  = list(DK = 50000, FD = 60000),

    optimization_modes = list(DK = "nfl_classic", FD = "nfl_classic"),
    # A 12-game Sunday window is a much bigger player pool than anything this
    # optimiser was tuned against before (270 players vs. CFB classic's ~140
    # or a 4-team fixture's ~35) -- both knobs below were still at the generic
    # default. Measured on the real W1 Sunday sheet: the candidate cut alone
    # (default 24+6/position) kept only 137 of 293 rosterable players, and
    # even AT that narrow cut the optimiser already finds 6,000+ distinct
    # lineups per platform -- max_lineups=5000 was the binding constraint,
    # not sim count. Widening the cut is cheap (measured 5.7s -> 6.7s greedy
    # time at 20k sims going from 24+6 to 60+15); this settled on 40+10 as a
    # first real-slate value -- revisit with the full scoring-time cost once
    # felt in practice (Phase 2/3 scale with max_lineups x sims).
    # max_lineups went to 10,000 and back to 5,000 (13 Sep 2026): 10k doubled
    # Phase 2/3 (~2.5 -> ~5 min at 50k sims) and a live 5k run already showed
    # good diversity -- the FLEX-variant fix carries the gain, not the count.
    max_lineups          = 5000,
    candidate_top_n      = 999,  # no cut (13 Sep 2026): mean-based cut dropped ceiling plays; per-sim ranking already filters. 20k sims: Phase 1 12s -> 20s, players used 184 -> 237
    candidate_cheap_n    = 999,

    # QB / RB / RB / WR / WR / WR / TE / FLEX / DST -- DK and FD, same shape.
    # The optimiser derives the LP position bounds from these counts plus the
    # FLEX eligibility (QB in [1,1], RB [2,3], WR [3,4], TE [1,2], DST [1,1]).
    position_slots = list(QB = 1, RB = 2, WR = 3, TE = 1, FLEX = 1, DST = 1),
    flex_eligible  = c("RB", "WR", "TE"),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack", label = "Team Stack")
    ),

    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE),
      list(name = "DKOwn",  label = "Own %",    type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore")
    ),

    download_formats = list(DK = "{Name} ({DKID})", FD = "{FDID}:{Name}"),

    input_file = list(
      type            = "excel",
      load_all_sheets = FALSE,
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(base = c("player"))
    ),

    # Bulk-upload column headers, in player-slot order. DK and FD classic are the
    # same nine slots; ps_classic_headers() renames the last one DEF for the FD
    # file. (FanDuel NFL classic has no kicker slot -- showdown only.)
    dk_export_slots = list(
      DK = c("QB", "RB", "RB", "WR", "WR", "WR", "TE", "FLEX", "DST"),
      FD = c("QB", "RB", "RB", "WR", "WR", "WR", "TE", "FLEX", "DST")
    ),

    simulation = list(
      function_name = "run_nfl_classic_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore", "FDScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKSalary", "FDID", "FDSalary")
      )
    )
  ),
  
  
  # ==========================================================================
  # GOLF SHOWDOWN (DK Round 1 showdown) -- FLEX (6 equal slots) and CAPTAIN
  # --------------------------------------------------------------------------
  # Same workbook as classic golf (Player / DKPts / Event tabs) plus SDSalary /
  # SDID on the Player tab (CPTSalary / CPTID for captain contests) and a
  # `Showdown` cell on the Event tab ("flex" or "captain"). Both entries MUST
  # sit before GOLF: detect_sport() returns the first match and a showdown sheet
  # also satisfies classic's Player + DKPts + W/T5/Cut check. A classic sheet has
  # neither the Showdown cell nor SDSalary, so it never lands here.
  # Engine: run_golf_showdown_simulation (golf_showdown_engine.R) -- puts the
  # sheet's SDSalary / SDID into the standard DKSalary / DKID metadata columns.
  # ==========================================================================
  GOLF_SHOWDOWN_FLEX = list(
    sport_name         = "GOLF_SHOWDOWN_FLEX",
    sport_display_name = "Golf Showdown (Flex)",
    player_label       = "Golfer",
    player_label_plural = "Golfers",

    detection = list(custom_detect = function(sheets, file_path = NULL)
      golf_showdown_detect(sheets, file_path, "flex")),

    showdown_mode = "flex",
    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),

    # Same exact per-sim optimum as classic golf (generate_golf_candidate_pool).
    max_lineups  = 10000,
    default_n_sims = 10000L,

    standard_metrics = c("WinRate", "Top1Pct", "Top5Pct", "Top10Pct", "Top20Pct",
                         "AvgScore", "TotalSalary", "AvgOwn"),
    custom_metrics = list(
      list(name = "EarlyLateCount", calculation = "custom", label = "EL Count", decimals = 0)
    ),
    metadata_columns = list(
      list(name = "TeeTimeGroup", label = "Tee Group", type = "text", display = TRUE, filter = TRUE)
    ),
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.5),
        list(name = "Top5",  label = "Top 5", step = 1),
        list(name = "Top10", label = "Top 10", step = 2),
        list(name = "Top20", label = "Top 20", step = 5)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore",
                platform_label = "DK Golf Showdown")
    ),
    download_formats = list(DK = "{Name} ({DKID})"),
    input_file = list(
      type            = "excel",
      required_sheets = c("Player", "DKPts"),
      player_sheet    = "Player",
      required_columns = list(
        base = c("Name", "W", "T5", "T10", "SDSalary", "SDID"),
        DK   = c("SDID", "SDSalary")
      )
    ),
    simulation = list(
      function_name = "run_golf_showdown_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore", "Pool", "FinishPosition"),
        metadata    = c("Player", "Pool", "TeeTimeGroup", "DKSalary", "DKOwn", "DKID", "SDSalary", "SDID")
      )
    ),
    lineup_metrics_function = "calculate_golf_lineup_metrics",
    dk_export_slots = list(DK = c("G", "G", "G", "G", "G", "G"))
  ),


  GOLF_SHOWDOWN_CAPTAIN = list(
    sport_name         = "GOLF_SHOWDOWN_CAPTAIN",
    sport_display_name = "Golf Showdown (Captain)",
    player_label       = "Golfer",
    player_label_plural = "Golfers",

    detection = list(custom_detect = function(sheets, file_path = NULL)
      golf_showdown_detect(sheets, file_path, "captain")),

    showdown_mode = "captain",
    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),

    # Every legal CPT + 5 in the salary band, ranked by winning-script hits
    # (find_optimal_lineups_enum_captain), as CFB / NHL showdown.
    optimization_modes = list(DK = "enum_captain"),
    max_lineups  = 5000,
    enum_salary_floor_frac = 0.97,
    enum_win_pct = 0.01,
    enum_keep    = 5000L,
    # A 60-golfer pool is 57M rosters in the $48.5k+ band (hours). Build the pool from the
    # top 40 golfers by mean score (~0.7M rosters at 0.97) and rank on 2,000 sims; scoring
    # downstream uses every golfer and every sim. Read in the DK button (app.R).
    enum_pool_top = 40L,
    enum_pool_value = 5L,     # of those 40, 5 are the best mean-per-dollar of the rest (cheap plays that make a lineup fit)
    enum_sims_max = 1000L,
    default_n_sims = 10000L,
    cash_games   = list(enabled = FALSE),

    showdown_config = list(
      DK = list(enabled = TRUE, captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5, mode = "captain")
    ),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
                         "TotalSalary", "AvgOwn"),
    custom_metrics = list(),
    metadata_columns = list(
      list(name = "TeeTimeGroup", label = "Tee Group", type = "text", display = TRUE, filter = TRUE)
    ),
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.5),
        list(name = "Top5",  label = "Top 5", step = 1),
        list(name = "Top10", label = "Top 10", step = 2),
        list(name = "Top20", label = "Top 20", step = 5)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "SDID", cpt_id = "CPTID", cpt_salary = "CPTSalary",
                ownership = "DKOwn", score = "DKScore", cpt_multiplier = 1.5,
                platform_label = "DK Golf Showdown")
    ),
    download_formats = list(DK = "{Name} ({SDID})", DK_CPT = "{Name} ({CPTID})"),
    input_file = list(
      type            = "excel",
      required_sheets = c("Player", "DKPts"),
      player_sheet    = "Player",
      required_columns = list(
        base = c("Name", "W", "T5", "T10", "SDSalary", "SDID", "CPTID"),
        DK   = c("SDID", "SDSalary", "CPTID")
      )
    ),
    simulation = list(
      function_name = "run_golf_showdown_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore", "Pool", "FinishPosition"),
        metadata    = c("Player", "Pool", "TeeTimeGroup", "DKSalary", "DKOwn", "DKID",
                        "SDSalary", "SDID", "CPTID", "CPTSalary")
      )
    ),
    dk_export_slots = list(DK = c("CPT", "FLEX", "FLEX", "FLEX", "FLEX", "FLEX"))
  ),


  # ==========================================================================
  # GOLF WEEKEND (DK "Weekend Golf": rounds 3 and 4 only, six golfers, $50k, no captain)
  # --------------------------------------------------------------------------
  # Same workbook and detection pattern as GOLF_SHOWDOWN_*: Event tab Showdown = "weekend" AND SDSalary on
  # the Player tab. R1 / R2 columns on the Player tab (real strokes to par) are fixed in every sim; the sim
  # plays rounds 3 and 4 and scores the two rounds together (see golf_showdown_engine.R). The pool is the
  # golfers with an SDSalary (those who made the cut). Optimizer = classic golf's exact per-sim optimum.
  # ==========================================================================
  GOLF_WEEKEND = list(
    sport_name         = "GOLF_WEEKEND",
    sport_display_name = "Golf Weekend (R3 + R4)",
    player_label       = "Golfer",
    player_label_plural = "Golfers",

    detection = list(custom_detect = function(sheets, file_path = NULL)
      golf_showdown_detect(sheets, file_path, "weekend")),

    showdown_mode = "flex",
    contest       = "weekend",
    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),
    max_lineups  = 10000,
    default_n_sims = 10000L,

    standard_metrics = c("WinRate", "Top1Pct", "Top5Pct", "Top10Pct", "Top20Pct",
                         "AvgScore", "TotalSalary", "AvgOwn"),
    custom_metrics = list(
      list(name = "EarlyLateCount", calculation = "custom", label = "EL Count", decimals = 0)
    ),
    metadata_columns = list(
      list(name = "TeeTimeGroup", label = "Tee Group", type = "text", display = TRUE, filter = TRUE)
    ),
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.5),
        list(name = "Top5",  label = "Top 5", step = 1),
        list(name = "Top10", label = "Top 10", step = 2),
        list(name = "Top20", label = "Top 20", step = 5)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore",
                platform_label = "DK Golf Weekend")
    ),
    download_formats = list(DK = "{Name} ({DKID})"),
    input_file = list(
      type            = "excel",
      required_sheets = c("Player", "DKPts"),
      player_sheet    = "Player",
      required_columns = list(
        base = c("Name", "W", "T5", "T10", "SDSalary", "SDID"),
        DK   = c("SDID", "SDSalary")
      )
    ),
    simulation = list(
      function_name = "run_golf_showdown_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore", "Pool", "FinishPosition"),
        metadata    = c("Player", "Pool", "TeeTimeGroup", "DKSalary", "DKOwn", "DKID", "SDSalary", "SDID")
      )
    ),
    lineup_metrics_function = "calculate_golf_lineup_metrics",
    dk_export_slots = list(DK = c("G", "G", "G", "G", "G", "G"))
  ),


  # ==========================================================================
  # GOLF
  # ==========================================================================
  GOLF = list(
    sport_name         = "GOLF",
    sport_display_name = "Golf",
    player_label       = "Golfer",
    player_label_plural = "Golfers",
    
    # Detection: Player sheet + DKPts sheet + golf probability columns
    # Checked AFTER Tennis (which also has a Player sheet) because golf
    # needs DKPts and tennis does not.
    detection = list(
      required_sheets   = c("Player", "DKPts"),
      required_columns  = c("W", "T5", "Cut"),   # golf-specific probability cols
      min_sheet_matches = 2,
      min_column_matches = 2
    ),
    
    platforms    = c("DK", "FD"),
    roster_sizes = list(DK = 6, FD = 6),
    salary_caps  = list(DK = 50000, FD = 60000),
    
    # Phase 1 is the exact per-sim optimum (generate_golf_candidate_pool). Every
    # sim yields a distinct lineup; above this many the pool keeps the best by
    # top-5% rate among all the optima.
    max_lineups      = 10000,
    
    standard_metrics = c(
      "WinRate", "Top1Pct", "Top5Pct", "Top10Pct", "Top20Pct",
      "AvgScore", "TotalSalary", "AvgOwn"
    ),
    
    # Golf custom metrics added after Phase 3
    custom_metrics = list(
      list(name = "ExpectedCuts", calculation = "custom", label = "Exp Cuts",  decimals = 2),
      list(name = "AtLeast6",     calculation = "custom", label = "All 6 Cut%", decimals = 1),
      list(name = "AtLeast5",     calculation = "custom", label = "5+ Cut%",    decimals = 1),
      list(name = "EarlyLateCount", calculation = "custom", label = "EL Count", decimals = 0)
    ),
    
    metadata_columns = list(
      list(name = "TeeTimeGroup", label = "Tee Group", type = "text",    display = TRUE,  filter = TRUE),
      list(name = "CutProb",      label = "Cut%",      type = "numeric", display = TRUE,  filter = FALSE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",   step = 0.1),
        list(name = "Top1",  label = "Top 1", step = 0.5),
        list(name = "Top5",  label = "Top 5", step = 1),
        list(name = "Top10", label = "Top 10", step = 2),
        list(name = "Top20", label = "Top 20", step = 5)
      ),
      range_filters = list(
        list(name = "Salary",   label = "Salary (K)", column = "TotalSalary",            step = 0.1, format = "salary_k"),
        list(name = "AvgOwn",   label = "Avg Own",    column = "AvgOwn",                step = 0.1, format = "decimal")
      ),
      # Cut-specific filters (hidden when no_cut = TRUE)
      cut_filters = list(
        list(name = "MinAt6",   label = "Min All 6 Cut%", column = "AtLeast6",     step = 1, default = 0),
        list(name = "MinAt5",   label = "Min 5+ Cut%",    column = "AtLeast5",     step = 1, default = 0),
        list(name = "MinExpCut",label = "Min Exp Cuts",   column = "ExpectedCuts", step = 0.1, default = 0)
      ),
      # Always-visible golf filters
      always_filters = list(
        list(name = "EarlyLate", label = "EarlyLate Count", column = "EarlyLateCount",
             type = "slider", min = 0, max = 6, default = c(0, 6), step = 1)
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore")
    ),
    
    download_formats = list(
      DK = "{Name} ({DKID})",
      FD = "{FDID}:{Name}"
    ),
    
    input_file = list(
      type            = "excel",
      required_sheets = c("Player", "DKPts"),
      player_sheet    = "Player",
      required_columns = list(
        base     = c("Name", "W", "T5", "T10", "Cut"),
        DK       = c("DKID", "DKOP"),
        FD       = c("FDID", "FDOP"),
        metadata = c("Pool")
      )
    ),
    
    simulation = list(
      function_name = "run_golf_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore", "Pool", "FinishPosition"),
        metadata    = c("Player", "Pool", "TeeTimeGroup", "CutProb",
                        "DKSalary", "DKOwn",
                        "FDSalary", "FDOwn")
      )
    ),
    
    # Called by add_custom_metrics() after Phase 3
    lineup_metrics_function = "calculate_golf_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    dk_export_slots = list(
      DK = c("G", "G", "G", "G", "G", "G"),
      FD = c("G", "G", "G", "G", "G", "G")
    )
  ),
  
  
  # ==========================================================================
  # F1 (Formula 1)
  # ==========================================================================
  F1 = list(
    sport_name          = "F1",
    sport_display_name  = "Formula 1",
    player_label        = "Driver",
    player_label_plural = "Drivers & Constructors",
    detection = list(
      required_sheets    = c("Drivers", "Constructors", "Classification"),
      required_columns   = c("DKID_Driver", "DKID_Captain", "LLMax"),
      min_sheet_matches  = 3,
      min_column_matches = 2
    ),
    platforms          = c("DK"),
    roster_sizes       = list(DK = 6),
    salary_caps        = list(DK = 50000),
    optimization_modes = list(DK = "combinatorial_captain"),
    simulation = list(
      function_name = "run_f1_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "DKSalary", "DKID", "Team")
      )
    ),
    lineup_metrics_function = "calculate_f1_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    # F1 DK: CPT (1.5x) + 4 Drivers + Constructor
    dk_export_slots = list(
      DK = c("CPT", "D", "D", "D", "D", "CNSTR")
    )
  ),
  
  # ==========================================================================
  # CBB (College Basketball)
  # ==========================================================================
  CBB = list(
    sport_name          = "CBB",
    sport_display_name  = "College Basketball",
    player_label        = "Player",
    player_label_plural = "Players",
    
    detection = list(
      # New format: IDs + Games + at least one Sim_ sheet
      # Old format: Slate + at least one Sim_ sheet (kept for backward compat)
      custom_detect = function(sheets, file_path = NULL) {
        has_sim <- any(grepl("^Sim_", sheets))
        new_fmt <- "IDs" %in% sheets && "Games" %in% sheets
        old_fmt <- "Slate" %in% sheets
        if (!has_sim || !(new_fmt || old_fmt)) return(FALSE)
        # Exclude NBA files (which have OverUnder in Games tab)
        if (new_fmt && !is.null(file_path)) {
          tryCatch({
            g <- suppressMessages(readxl::read_excel(file_path, sheet="Games", n_max=1))
            if ("OverUnder" %in% names(g)) return(FALSE)  # NBA, not CBB
          }, error = function(e) NULL)
        }
        TRUE
      }
    ),
    
    platforms          = c("DK", "FD", "SD"),
    roster_sizes       = list(DK = 8, FD = 8, SD = 6),
    salary_caps        = list(DK = 50000, FD = 50000, SD = 50000),
    # LP-based with position constraints (3G / 3F / 2UTIL)
    optimization_modes = list(DK = "standard", FD = "standard", SD = "captain"),
    pool_spread = 0,   # CBB classic ranking spread (find_optimal_lineups_cbb_par), 0 = off
    max_lineups        = 5000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn"
    ),
    
    custom_metrics = list(),
    
    metadata_columns = list(
      list(name = "Team",     label = "Team",     type = "text", display = TRUE,  filter = TRUE),
      list(name = "PosGroup", label = "Position", type = "text", display = TRUE,  filter = TRUE),
      list(name = "GameKey",  label = "Game",     type = "text", display = FALSE, filter = FALSE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.5),
        list(name = "Top10", label = "Top 10", step = 1),
        list(name = "Top20", label = "Top 20", step = 2)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore")
    ),
    
    download_formats = list(
      DK = "{Name} ({DKID})",
      FD = "{Name} ({FDID})"
    ),
    
    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      player_sheet    = "IDs"   # new format; read_cbb_input() handles old Slate format too
    ),
    
    simulation = list(
      function_name = "run_cbb_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore"),
        metadata    = c("Player", "DKID", "DKSalary", "DKOwn",
                        "Team", "PosGroup", "GameKey", "GameTime", "GameRank")
      )
    ),
    
    # CBB-specific position slot structure for optimizer
    # DK Classic: 3G + 3F + 2UTIL(G or F) = 8 players
    position_slots = list(
      G    = 3,
      F    = 3,
      UTIL = 2
    ),
    
    lineup_metrics_function = "calculate_cbb_lineup_metrics",
    
    # DK bulk upload column headers (in player slot order)
    # CBB DK: 3G + 3F + 2UTIL | FD: 4G + 3F + 1UTIL | SD: CPT + 5UTIL
    dk_export_slots = list(
      DK = c("G", "G", "G", "F", "F", "F", "UTIL", "UTIL"),
      FD = c("G", "G", "G", "G", "F", "F", "F", "UTIL"),
      SD = c("CPT", "UTIL", "UTIL", "UTIL", "UTIL", "UTIL")
    )
  ),
  
  # ==========================================================================
  # NFL PRESEASON
  # --------------------------------------------------------------------------
  # A separate sport, not a mode of NFL. The regular-season config detects on
  # <TEAM>_Rushing / _Receiving / _Passing plus Similar_Games and its engine
  # picks 100 similar games weighted 50% total / 40% spread. The preseason
  # engine bootstraps WHOLE real games -- both teams, every drive -- and has no
  # Similar_Games concept at all. Sharing one config would make the detection
  # function ambiguous and put two unrelated engines behind one name.
  #
  # NO SALARY, NO OWNERSHIP. A preseason slate prices every player identically
  # ($7,600 DK / $8,000 FD), so the cap cannot bind: six players cost 45,600
  # against a 50,000 cap and a 1.5x showdown captain reaches only 49,400. There
  # is no ownership to project either. Every metric and filter built on them is
  # REMOVED rather than shown empty -- a zeroed AvgOwn column invites filtering
  # on noise. Lineup selection therefore rests entirely on projection and the
  # simulation's variance.
  # ==========================================================================
  NFL_PRESEASON = list(
    sport_name         = "NFL_PRESEASON",
    sport_display_name = "NFL Preseason",
    player_label       = "Player",
    player_label_plural = "Players",

    detection = list(
      # A Sim_<A>_vs_<B> pool and an IDs tab, and none of the regular-season
      # sheets. That combination is unique to a preseason workbook.
      custom_detect = function(sheets, file_path = NULL) {
        # 21 Oct 2026: an old-format NBA workbook (IDs, Games, team tabs, Sim_<home>_vs_<away>) has the same sheet names. It is told apart by its COLUMNS: some tab carries both
        # OverUnder and HomeSpread (NBA / CBB game lines), which a preseason workbook does not. Only read when the cheap checks above already pass.
        nba_lines <- function() {
          if (is.null(file_path)) return(FALSE)
          for (s in sheets) {
            cols <- tryCatch(names(suppressMessages(readxl::read_excel(file_path, sheet = s, n_max = 0))), error = function(e) character())
            if (all(c("OverUnder", "HomeSpread") %in% cols)) return(TRUE)
          }
          FALSE
        }
        any(grepl("^Sim_", sheets)) && "IDs" %in% sheets &&
          !("Similar_Games" %in% sheets) &&
          !any(grepl("_Rushing$", sheets)) &&
          !nba_lines()
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK", "FD"),
    roster_sizes = list(DK = 6, FD = 6),
    salary_caps  = list(DK = 50000, FD = 60000),

    # A preseason slate is a SINGLE GAME, so it is showdown only -- DK lists
    # every player twice (CPT and FLEX, different ids, 1.5x captain salary) and
    # FanDuel has an MVP. Running it as a classic slate would ignore the captain
    # slot entirely and lose the Cpt/Util exposure split, which is most of the
    # roster-construction decision on a one-game slate.
    #
    # The cap still never binds: 1.5 x 7,600 + 5 x 7,600 = 49,400 against
    # 50,000 on DK, and 12,000 + 5 x 8,000 = 52,000 against 60,000 on FD.
    optimization_modes = list(DK = "combinatorial_captain",
                              FD = "combinatorial_mvp"),
    max_lineups        = 5000,

    showdown_config = list(
      DK = list(enabled = TRUE, captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5, mode = "captain"),
      FD = list(enabled = TRUE, mvp_multiplier = 1.5,
                mvp_salary_multiplier = 1.5, mode = "mvp")
    ),

    # TotalSalary and AvgOwn dropped: both are constants on a preseason slate.
    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack",
           label = "Team Stack")
    ),

    # DKProj is renamed to "ETR" by the projections table, which is how the
    # sim's average lands beside ETR's own number for comparison.
    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = FALSE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    # Salary and ownership columns are emitted by the engine as constants
    # (7600 / 8000 / 0) because the optimiser, downloads and lineup tables all
    # read them by name. They carry no information on a preseason slate.
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore",
                has_mvp = TRUE, mvp_multiplier = 1.5, mvp_salary_multiplier = 1.5)
    ),

    download_formats = list(DK = "{Name} ({DKID})", FD = "{FDID}:{Name}"),

    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      required_sheets = c("IDs"),
      player_sheet    = "IDs",
      required_columns = list(
        base     = c("Name", "Team"),
        DK       = c("DKID", "Pos"),
        FD       = c("FDID"),
        metadata = c("Team")
      )
    ),

    simulation = list(
      function_name = "run_nfl_preseason_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore", "FDScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKCID", "FDID")
      )
    )
  ),

  # ==========================================================================
  # NFL PRESEASON CLASSIC (multi-game slate)
  # --------------------------------------------------------------------------
  # Same engine as NFL_PRESEASON, different workbook shape and roster. The
  # showdown file carries one Sim_<A>_vs_<B> pool; this one carries a Pool tab
  # holding every game's pool keyed by GameKey, plus a Games tab. Detection
  # keys on that difference.
  #
  # NO SALARY TRADEOFF. DraftKings prices a preseason classic slate flat --
  # every player 5,500 -- so nine of them cost 49,500 against a 50,000 cap and
  # it fits with 500 to spare. The cap can never bind, which means the position
  # constrained optimum needs no linear program at all: best QB, best two RB,
  # best three WR, best TE, best DST, then the best remaining flex is exactly
  # optimal. Hence the dedicated mode below rather than "standard".
  # ==========================================================================
  NFL_PRESEASON_CLASSIC = list(
    sport_name          = "NFL_PRESEASON_CLASSIC",
    sport_display_name  = "NFL Preseason (Classic)",
    player_label        = "Player",
    player_label_plural = "Players",

    detection = list(
      custom_detect = function(sheets, file_path = NULL) {
        "Pool" %in% sheets && "Games" %in% sheets && "IDs" %in% sheets &&
          !any(grepl("^Sim_", sheets)) &&
          !("Similar_Games" %in% sheets) &&
          !any(grepl("_Rushing$", sheets))
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK", "FD", "SD"),
    roster_sizes = list(DK = 9, FD = 9, SD = 6),
    salary_caps  = list(DK = 50000, FD = 60000, SD = 50000),

    optimization_modes = list(DK = "preseason_classic", FD = "preseason_classic",
                              SD = "combinatorial_captain"),
    max_lineups        = 5000,

    # Preseason is the degenerate case for lineup counting: the space is ~4.5e12
    # and EVERY sim's optimum is unique, so Top1Count is 1 for every candidate
    # and carries no signal. Measured at 50k sims, a three-game slate still gave
    # 49,992 distinct optima -- shrinking the slate does not help. The candidate
    # cut is therefore made on lineup quality (sum of player means), and
    # pool_spread softens that cut into a weighted sample so the pool does not
    # collapse onto chalk: a hard top-5,000 of 100k is a top-5% cut and put one
    # quarterback in 78% of it. Units are lineup POINTS; 0 restores the hard cut.
    # Phase 1 candidate cut. "top5" ranks on how often a lineup lands in the top
    # 5% across sims rather than on its mean; measured over three real contests
    # it ties the mean cut on good slates, beats it on bad ones, and always
    # concentrates less. pool_spread is the Gumbel softener on top of that
    # ranking and is OFF -- the diversity should come from the metric, not from
    # injected noise. phase1_sims only sizes the ranking estimate (Spearman vs
    # the full 50k run is 0.989 at 2,500); the simulation itself uses every sim.
    # 2,500 is measured, not guessed: against the mean cut it costs +13s and gives
    # max exposure 70.7% vs 79.4%. Raising it to 5,000 (+12s) or 10,000 (+49s)
    # changes neither the exposures nor the lineups, so it buys nothing.
    phase1_metric      = "top5",
    phase1_sims        = 2500L,
    pool_spread        = 0,

    showdown_config = list(
      SD = list(enabled = TRUE, captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5, mode = "captain")
    ),

    # DK classic: QB, RB, RB, WR, WR, WR, TE, FLEX, DST
    position_slots = list(QB = 1, RB = 2, WR = 3, TE = 1, FLEX = 1, DST = 1),
    flex_eligible  = c("RB", "WR", "TE"),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack",
           label = "Team Stack")
    ),

    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore"),
      SD = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore")
    ),

    download_formats = list(DK = "{Name} ({DKID})", FD = "{FDID}:{Name}",
                            SD = "{Name} ({DKID})"),

    dk_export_slots = list(
      DK = c("QB","RB","RB","WR","WR","WR","TE","FLEX","DST"),
      FD = c("QB","RB","RB","WR","WR","WR","TE","FLEX","DST"),
      SD = c("CPT","FLEX","FLEX","FLEX","FLEX","FLEX")
    ),

    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      required_sheets = c("Games", "Pool", "IDs"),
      player_sheet    = "IDs",
      required_columns = list(
        base     = c("Player", "Team"),
        DK       = c("DK_ID", "Pos"),
        FD       = c("FD_ID"),
        metadata = c("Team")
      )
    ),

    simulation = list(
      function_name = "run_nfl_preseason_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore", "FDScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "FDID")
      )
    )
  ),

  # ==========================================================================
  # NBA (National Basketball Association)
  # ==========================================================================
  NBA = list(
    sport_name          = "NBA",
    sport_display_name  = "NBA",
    player_label        = "Player",
    player_label_plural = "Players",
    
    detection = list(
      # NBA input: IDs + Games + at least one Sim_ sheet
      # Distinguished from CBB by presence of OverUnder / HomeSpread in Games tab
      custom_detect = function(sheets, file_path = NULL) {
        has_sim   <- any(grepl("^Sim_", sheets)) || "Profiles" %in% sheets   # v2 workbooks carry Profiles instead
        has_ids   <- "IDs" %in% sheets || "Players" %in% sheets
        has_games <- "Games" %in% sheets
        if (!has_sim || !has_ids || !has_games) return(FALSE)
        # Confirm NBA (not CBB) by checking for OverUnder in Games sheet
        if (!is.null(file_path)) {
          tryCatch({
            g <- suppressMessages(readxl::read_excel(file_path, sheet="Games", n_max=1))
            return("OverUnder" %in% names(g))
          }, error = function(e) FALSE)
        }
        TRUE  # fallback if no path
      }
    ),
    
    platforms          = c("DK", "FD", "SD"),
    roster_sizes       = list(DK = 8, FD = 9, SD = 6),
    salary_caps        = list(DK = 50000, FD = 60000, SD = 50000),
    optimization_modes = list(DK = "standard", FD = "standard", SD = "captain"),
    max_lineups        = 5000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn"
    ),
    
    custom_metrics = list(),
    
    metadata_columns = list(
      list(name = "Team",     label = "Team",     type = "text", display = TRUE,  filter = TRUE),
      list(name = "PosGroup", label = "Position", type = "text", display = TRUE,  filter = TRUE),
      list(name = "GameKey",  label = "Game",     type = "text", display = FALSE, filter = FALSE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.5),
        list(name = "Top10", label = "Top 10", step = 1),
        list(name = "Top20", label = "Top 20", step = 2)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      FD = list(salary = "FDSalary", id = "FDID", ownership = "FDOwn", score = "FDScore"),
      SD = list(salary = "SDSalary", id = "SDID", cpt_id = "CPTID",
                ownership = "DKOwn", score = "DKScore", cpt_multiplier = 1.5,
                platform_label = "DK Showdown")
    ),
    
    download_formats = list(
      DK     = "{Name} ({DKID})",
      FD     = "{Name} ({FDID})",
      SD     = "{Name} ({SDID})",
      SD_CPT = "{Name} ({CPTID})"
    ),
    
    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      player_sheet    = NULL  # read_nba_input() handles IDs/SD-only detection
    ),
    
    simulation = list(
      function_name = "run_nba_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore", "FDScore"),
        metadata    = c("Player", "DKID", "DKSalary", "DKOwn",
                        "FDID", "FDSalary", "FDOwn",
                        "Team", "PosGroup", "GameKey", "GameTime", "GameRank")
      )
    ),
    
    lineup_metrics_function = "calculate_nba_lineup_metrics",
    
    # DK: PG/SG/SF/PF/C/G/F/UTIL | FD: PG/PG/SG/SG/SF/SF/PF/PF/C | SD: CPT+5UTIL
    dk_export_slots = list(
      DK = c("PG", "SG", "SF", "PF", "C", "G", "F", "UTIL"),
      FD = c("PG", "PG", "SG", "SG", "SF", "SF", "PF", "PF", "C"),
      SD = c("CPT", "UTIL", "UTIL", "UTIL", "UTIL", "UTIL")
    )
  ),
  
  
  # ==========================================================================
  # SOCCER
  # ==========================================================================
  SOCCER = list(
    sport_name         = "SOCCER",
    sport_display_name = "Soccer",
    player_label       = "Player",
    player_label_plural = "Players",
    
    detection = list(
      required_sheets   = c("Games", "Players"),
      required_columns  = c("Goal_Share", "Shot_Share"),
      min_sheet_matches = 2,
      min_column_matches = 1
    ),
    
    platforms    = c("DK", "SD"),
    roster_sizes = list(DK = 8, SD = 6),
    salary_caps  = list(DK = 50000, SD = 50000),
    optimization_modes = list(DK = "lp", SD = "captain"),
    max_lineups  = 5000,
    
    standard_metrics = c(
      "WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate",
      "TotalSalary", "AvgOwn"
    ),
    
    custom_metrics = list(),
    
    metadata_columns = list(
      list(name = "Team",     label = "Team",     type = "text", display = TRUE, filter = TRUE),
      list(name = "PosGroup", label = "Position", type = "text", display = TRUE, filter = TRUE),
      list(name = "GameKey",  label = "Game",     type = "text", display = FALSE, filter = FALSE)
    ),
    
    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.5),
        list(name = "Top10", label = "Top 10", step = 1),
        list(name = "Top20", label = "Top 20", step = 2)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k"),
        list(name = "AvgOwn", label = "Avg Own",    column = "AvgOwn",      step = 0.1, format = "decimal")
      )
    ),
    
    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      SD = list(salary = "SDSalary", id = "SDID", ownership = "DKOwn", score = "DKScore")
    ),
    
    download_formats = list(
      DK = "{Player} ({DKID})",
      SD = "{Player} ({SDID})"
    ),
    
    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      player_sheet    = "Players",
      required_sheets = c("Games", "Players", "IDs"),
      required_columns = list(
        base = c("Player", "Team", "Opp", "Pos"),
        DK   = c("DK_Salary", "DK_ID")
      )
    ),
    
    simulation = list(
      function_name = "run_soccer_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "DKSalary", "DKID", "DKOwn",
                        "Team", "PosGroup", "GameKey")
      )
    ),
    
    lineup_metrics_function = "calculate_soccer_lineup_metrics",
    
    dk_export_slots = list(
      DK = c("F", "F", "M", "M", "D", "D", "GK", "UTIL"),
      SD = c("CPT", "FLEX", "FLEX", "FLEX", "FLEX", "FLEX")
    )
  )
  
  
  ,

  # ==========================================================================
  # COLLEGE FOOTBALL (showdown)
  # --------------------------------------------------------------------------
  # A single game, so showdown only. The workbook is unlike every other sport
  # here: ONE TAB PER TEAM, named by DK TeamAbbrev, with the player table in
  # columns A..Q and the team-level inputs (kicker, both returners, the pass-
  # share target) in a label/value block beside them from column S. Plus a
  # `game` tab carrying the market.
  #
  # Detection keys on exactly that -- a `game` tab plus at least two others,
  # and a `usage` column, which no other sport's workbook has.
  #
  # The engine reads it through read_cfb_input() rather than the generic
  # loader, because the generic path cannot express "columns A:Q of every tab
  # except one, plus a side block".
  # ==========================================================================
  CFB = list(
    sport_name         = "CFB",
    sport_display_name = "College Football",
    player_label       = "Player",
    player_label_plural = "Players",

    detection = list(
      custom_detect = function(sheets, file_path = NULL) {
        has_game <- any(tolower(sheets) == "game")
        if (!has_game || length(sheets) < 3) return(FALSE)
        # A classic sheet looks identical here (game tab + usage cols). Two
        # signals split them, newest first: an `in_classics` column means the
        # multi-slate workbook (its game tab is the full card -> classic); a
        # legacy sheet says so in `slate_type`. Showdown wins the CFB entry,
        # classic is CFB_CLASSIC below.
        gt <- sheets[tolower(sheets) == "game"][1]
        gh <- tryCatch(readxl::read_excel(file_path, sheet = gt, n_max = 1),
                       error = function(e) NULL)
        st <- if (is.null(gh) || !"slate_type" %in% names(gh)) NA_character_
              else tolower(as.character(gh$slate_type[1]))
        is_classic <- (!is.null(gh) && "in_classics" %in% names(gh)) ||
                      (!is.na(st) && st == "classic")
        if (is_classic) return(FALSE)
        tm <- setdiff(sheets, c(sheets[tolower(sheets) == "game"], sheets[startsWith(sheets, "_")]))[1]
        cols <- tryCatch(names(readxl::read_excel(file_path, sheet = tm, n_max = 1)),
                         error = function(e) character(0))
        # A CFB team tab carries carry_usage plus a catch schema. That is
        # either the old `usage` column or the five band columns that
        # replaced it on 1 Sep 2026 -- accept both, so archived sheets and
        # new ones detect the same.
        "carry_usage" %in% cols &&
          ("usage" %in% cols ||
           all(c("0-2", "3-7", "8-15", "16-30", "31+") %in% cols))
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK"),
    roster_sizes = list(DK = 6),
    salary_caps  = list(DK = 50000),

    optimization_modes = list(DK = "enum_captain"),
    max_lineups        = 5000,
    # Same switch as NFL showdown -- see find_optimal_lineups_enum_captain.
    # Measured on the FSU@SMU showdown (27 players): ~61k legal lineups at
    # floor 0.88, smaller than NFL's ~135k, so Phase 1 should run faster there.
    # Tighter than the showdown default of 0.88. With 24 golfers and only six
    # slots there is no reason to leave $6,000 on the table in a Cup -- the
    # lineups that actually win all sit at $48,500+, and the wide band was
    # sending hundreds of thousands of dead rosters into Phase 1 scoring.
    enum_salary_floor_frac = 0.97,
    enum_win_pct           = 0.01,
    # 6 Oct 2026 back-test (154 CFB showdown contests, 13 slates; gts-loop/contest-review/cfb/sd_pool_size):
    # band of the top 10k rosters by salary + keep the top 1,000 by winning-script hits beat 100k/10k on
    # whole-pool cash (+6.3 pts) and ROI (+31 pts), 12 of 13 slates; top-150 sorted picks unchanged.
    # Keep 2,000, not 1,000 (Andrew: 1k too concentrated): 28 of 29 players and ~17 captains used vs 26
    # and 14 at 1k; pool holds a winning-score lineup in 95% of contests (1k 91%, today 97%); cash 26.5%.
    enum_band_target       = 10000L,
    enum_keep              = 2000L,
    default_n_sims         = 25000L,

    showdown_config = list(
      DK = list(enabled = TRUE, captain_multiplier = 1.5,
                captain_salary_multiplier = 1.5, mode = "captain")
    ),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack",
           label = "Team Stack")
    ),

    # DKProj / DKOwn arrive from an optional `projections` tab in the workbook
    # (Player + ETR + Own). Absent, they stay empty and nothing else changes.
    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE),
      # DKOwn is FLEX ownership, CPTOwn the captain figure. Kept apart because a
      # showdown slate prices the two slots very differently -- Jaden Craig went
      # 25.6% captain against 60.1% flex on the Dublin board.
      list(name = "DKOwn",  label = "Flex Own %", type = "numeric", display = TRUE, filter = FALSE),
      list(name = "CPTOwn", label = "CPT Own %",  type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", cpt_id = "DKCID",
                ownership = "DKOwn", cpt_ownership = "CPTOwn",
                score = "DKScore", cpt_multiplier = 1.5)
    ),

    download_formats = list(DK = "{Name} ({DKID})", DK_CPT = "{Name} ({DKCID})"),

    input_file = list(
      type            = "excel",
      load_all_sheets = FALSE,
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(base = c("player"), DK = c("usage"))
    ),

    simulation = list(
      function_name = "run_cfb_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKCID")
      )
    )
  )

  ,

  # ==========================================================================
  # COLLEGE FOOTBALL (classic -- full multi-game slate)
  # --------------------------------------------------------------------------
  # Same workbook shape as showdown (one tab per team, a `game` tab, an
  # optional `projections` tab) but the `game` tab has ONE ROW PER GAME and
  # carries slate_type = "classic" plus start_order (kickoff rank). No K and
  # no DST on a CFB classic slate, so positions are QB/RB/WR only and the
  # engine's scoring is unchanged from showdown.
  #
  # Roster is DK's QB / RB / RB / WR / WR / WR / FLEX / SFLEX, $50,000. FLEX
  # takes RB/WR, SFLEX (superflex) takes QB/RB/WR. Salaries run $3k-$9k so the
  # cap binds -- the optimiser is an exact per-sim LP (mode "cfb_classic").
  #
  # Detection: a `game` tab whose slate_type is "classic". The showdown CFB
  # entry above bails out on that same string, so order does not matter.
  # ==========================================================================
  CFB_CLASSIC = list(
    sport_name         = "CFB_CLASSIC",
    sport_display_name = "College Football (Classic)",
    player_label       = "Player",
    player_label_plural = "Players",

    detection = list(
      custom_detect = function(sheets, file_path = NULL) {
        if (!any(tolower(sheets) == "game")) return(FALSE)
        gt <- sheets[tolower(sheets) == "game"][1]
        # Classic when the game tab carries `in_classics` (the multi-slate
        # workbook -- its game tab is the whole card) or, on a legacy sheet,
        # slate_type == "classic".
        gh <- tryCatch(readxl::read_excel(file_path, sheet = gt, n_max = 1),
                       error = function(e) NULL)
        st <- if (is.null(gh) || !"slate_type" %in% names(gh)) NA_character_
              else tolower(as.character(gh$slate_type[1]))
        is_classic <- (!is.null(gh) && "in_classics" %in% names(gh)) ||
                      (!is.na(st) && st == "classic")
        if (!is_classic) return(FALSE)
        tm <- setdiff(sheets, c(sheets[tolower(sheets) == "game"], sheets[startsWith(sheets, "_")],
                                sheets[tolower(sheets) %in% c("projections", "etr")]))[1]
        cols <- tryCatch(names(readxl::read_excel(file_path, sheet = tm, n_max = 1)),
                         error = function(e) character(0))
        # A CFB team tab carries carry_usage plus a catch schema. That is
        # either the old `usage` column or the five band columns that
        # replaced it on 1 Sep 2026 -- accept both, so archived sheets and
        # new ones detect the same.
        "carry_usage" %in% cols &&
          ("usage" %in% cols ||
           all(c("0-2", "3-7", "8-15", "16-30", "31+") %in% cols))
      },
      required_sheets    = NULL,
      required_columns   = NULL,
      min_sheet_matches  = 0,
      min_column_matches = 0
    ),

    platforms    = c("DK"),
    roster_sizes = list(DK = 8),
    salary_caps  = list(DK = 50000),

    optimization_modes = list(DK = "cfb_classic"),
    max_lineups        = 5000,

    # QB/RB/RB/WR/WR/WR/FLEX/SFLEX. The optimiser derives the LP position
    # bounds from these three counts plus the flex eligibilities.
    position_slots  = list(QB = 1, RB = 2, WR = 3, FLEX = 1, SFLEX = 1),
    flex_eligible   = c("RB", "WR"),
    sflex_eligible  = c("QB", "RB", "WR"),
    dk_export_slots = list(DK = c("QB", "RB", "RB", "WR", "WR", "WR", "FLEX", "SFLEX")),

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate"),

    custom_metrics = list(
      list(name = "TeamStack", source = "Team", calculation = "team_stack",
           label = "Team Stack")
    ),

    # One ownership number on a classic slate -- no captain slot to price
    # separately -- so DKOwn only, no CPTOwn.
    metadata_columns = list(
      list(name = "Pos",    label = "Position", type = "text",    display = TRUE, filter = TRUE),
      list(name = "Team",   label = "Team",     type = "text",    display = TRUE, filter = TRUE),
      list(name = "DKProj", label = "ETR",      type = "numeric", display = TRUE, filter = FALSE),
      list(name = "DKOwn",  label = "Own %",    type = "numeric", display = TRUE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.1),
        list(name = "Top10", label = "Top 10", step = 0.1),
        list(name = "Top20", label = "Top 20", step = 0.1)
      ),
      range_filters = list()
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID",
                ownership = "DKOwn", score = "DKScore")
    ),

    download_formats = list(DK = "{Name} ({DKID})"),

    input_file = list(
      type            = "excel",
      load_all_sheets = FALSE,
      required_sheets = NULL,
      player_sheet    = NULL,
      required_columns = list(base = c("player"), DK = c("usage"))
    ),

    simulation = list(
      function_name = "run_cfb_classic_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "Team", "DKScore"),
        metadata    = c("Player", "Team", "Pos", "DKID")
      )
    )
  ),


  # ==========================================================================
  # NHL  --  DK classic (C C W W W D D G UTIL) + DK showdown (CPT 1.5x + 5)
  # ==========================================================================
  # One workbook per night from GTS/NHL/R/live/build_slate.R; every game is
  # simulated once, the classic uses its games, each showdown its own game.
  # nhl_engine.R has the engine, the classic optimiser and the upload format.
  NHL = list(
    sport_name          = "NHL",
    sport_display_name  = "NHL",
    player_label        = "Player",
    player_label_plural = "Players",

    detection = list(
      # Games + Players + Goalies + Model_*, and a Model_Games tab carrying the
      # model's log SOG matchup (lrel_h) -- no other sport's workbook has that column.
      custom_detect = function(sheets, file_path = NULL) {
        if (!all(c("Games", "Players", "Goalies", "Model_Games", "Model_Players") %in% sheets)) return(FALSE)
        if (is.null(file_path)) return(TRUE)
        g <- tryCatch(suppressMessages(readxl::read_excel(file_path, sheet = "Model_Games", n_max = 1)),
                      error = function(e) NULL)
        !is.null(g) && "lrel_h" %in% names(g)
      }
    ),

    platforms          = c("DK", "SD"),
    roster_sizes       = list(DK = 9, SD = 6),
    salary_caps        = list(DK = 50000, SD = 50000),
    optimization_modes = list(DK = "nhl_classic", SD = "enum_captain"),
    max_lineups        = 5000,
    candidate_top_n    = 999,   # no mean-based cut (NFL classic's 13 Sep lesson: it drops ceiling plays)

    standard_metrics = c("WinRate", "Top1Rate", "Top5Rate", "Top10Rate", "Top20Rate", "TotalSalary"),
    custom_metrics   = list(),

    metadata_columns = list(
      list(name = "Team",     label = "Team",     type = "text", display = TRUE,  filter = TRUE),
      list(name = "Pos",      label = "Position", type = "text", display = TRUE,  filter = TRUE),
      list(name = "GameKey",  label = "Game",     type = "text", display = FALSE, filter = FALSE)
    ),

    portfolio_filters = list(
      rate_minimums = list(
        list(name = "Win",   label = "Win",    step = 0.1),
        list(name = "Top1",  label = "Top 1",  step = 0.1),
        list(name = "Top5",  label = "Top 5",  step = 0.5),
        list(name = "Top10", label = "Top 10", step = 1),
        list(name = "Top20", label = "Top 20", step = 2)
      ),
      range_filters = list(
        list(name = "Salary", label = "Salary (K)", column = "TotalSalary", step = 0.1, format = "salary_k")
      )
    ),

    platform_columns = list(
      DK = list(salary = "DKSalary", id = "DKID", ownership = "DKOwn", score = "DKScore"),
      SD = list(salary = "SDSalary", id = "SDID", cpt_id = "SDCID",
                ownership = "DKOwn", score = "DKScore", cpt_multiplier = 1.5,
                platform_label = "DK Showdown")
    ),

    download_formats = list(
      DK     = "{Name} ({DKID})",
      SD     = "{Name} ({SDID})",
      SD_CPT = "{Name} ({SDCID})"
    ),

    input_file = list(
      type            = "excel",
      load_all_sheets = TRUE,
      player_sheet    = NULL  # read_nhl_input() reads Games / Players / Goalies / IDs_<dg>
    ),

    simulation = list(
      function_name = "run_nhl_simulation",
      output_format = list(
        sim_results = c("SimID", "Player", "DKScore"),
        metadata    = c("Player", "Team", "Pos", "DKID", "DKUID", "DKSalary",
                        "SDID", "SDCID", "SDSalary", "GameKey", "ShowdownFile")
      )
    ),

    dk_export_slots = list(
      DK = c("C", "C", "W", "W", "W", "D", "D", "G", "UTIL"),
      SD = c("CPT", "UTIL", "UTIL", "UTIL", "UTIL", "UTIL")
    )
  )
)


# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

detect_sport <- function(file_path) {
  file_ext <- tools::file_ext(file_path)

  # A .rds input is a draws file: one simulated week per row, written by a
  # pipeline outside the app. It names its own sport in a marker field, so
  # there is nothing to sniff.
  if (tolower(file_ext) == "rds") {
    d <- tryCatch(readRDS(file_path), error = function(e) NULL)
    if (is.list(d) && !is.null(d$gts_sport) && d$gts_sport %in% names(SPORT_CONFIGS))
      return(d$gts_sport)
    return(NULL)
  }
  
  if (file_ext %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(file_path)
    
    for (sport_name in names(SPORT_CONFIGS)) {
      config    <- SPORT_CONFIGS[[sport_name]]
      detection <- config$detection
      
      # Custom detect function (NFL)
      if (!is.null(detection$custom_detect)) {
        if (detection$custom_detect(sheets, file_path)) return(sport_name)
        next
      }
      
      # Sheet-based detection
      if (!is.null(detection$required_sheets)) {
        n_matches <- sum(detection$required_sheets %in% sheets)
        if (n_matches >= detection$min_sheet_matches) {
          # For sports that also need column matches (e.g. Golf vs Tennis),
          # do a quick column check on the player sheet
          if (!is.null(detection$required_columns) && detection$min_column_matches > 0) {
            player_sheet <- config$input_file$player_sheet
            if (!is.null(player_sheet) && player_sheet %in% sheets) {
              first_row <- suppressMessages(
                readxl::read_excel(file_path, sheet = player_sheet, n_max = 1)
              )
              col_matches <- sum(detection$required_columns %in% names(first_row))
              if (col_matches >= detection$min_column_matches) return(sport_name)
            } else {
              return(sport_name)
            }
          } else {
            return(sport_name)
          }
        }
      }
    }
    
    # Column-only detection fallback (Tennis)
    first_row  <- suppressMessages(readxl::read_excel(file_path, sheet = 1, n_max = 1))
    col_names  <- names(first_row)
    
    for (sport_name in names(SPORT_CONFIGS)) {
      config    <- SPORT_CONFIGS[[sport_name]]
      detection <- config$detection
      if (!is.null(detection$required_columns) && is.null(detection$required_sheets)) {
        col_matches <- sum(detection$required_columns %in% col_names)
        if (col_matches >= detection$min_column_matches) return(sport_name)
      }
    }
    
  } else if (file_ext == "csv") {
    first_row <- read.csv(file_path, nrows = 1, check.names = FALSE)
    col_names <- names(first_row)
    for (sport_name in names(SPORT_CONFIGS)) {
      config    <- SPORT_CONFIGS[[sport_name]]
      detection <- config$detection
      if (!is.null(detection$required_columns)) {
        col_matches <- sum(detection$required_columns %in% col_names)
        if (col_matches >= detection$min_column_matches) return(sport_name)
      }
    }
  }
  
  stop(
    "Could not detect sport from input file.\n",
    "Supported sports: ", paste(names(SPORT_CONFIGS), collapse = ", "), "\n",
    "Please check your file format matches one of the supported sports."
  )
}


get_sport_config <- function(sport) {
  if (!sport %in% names(SPORT_CONFIGS)) {
    stop(paste("Unknown sport:", sport, "\nAvailable sports:",
               paste(names(SPORT_CONFIGS), collapse = ", ")))
  }
  SPORT_CONFIGS[[sport]]
}


get_all_metrics <- function(config) {
  metrics <- config$standard_metrics
  if (!is.null(config$custom_metrics)) {
    custom_names <- sapply(config$custom_metrics, function(x) x$name)
    metrics <- c(metrics, custom_names)
  }
  metrics
}


get_platform_config <- function(config, platform) {
  if (!platform %in% config$platforms) {
    stop(paste("Platform", platform, "not available for", config$sport_name))
  }
  list(
    salary_cap   = config$salary_caps[[platform]],
    roster_size  = config$roster_sizes[[platform]],
    columns      = config$platform_columns[[platform]],
    download_format = config$download_formats[[platform]]
  )
}


validate_simulation_output <- function(sim_results, metadata, config) {
  expected_sim  <- config$simulation$output_format$sim_results
  missing_sim   <- setdiff(expected_sim, names(sim_results))
  if (length(missing_sim) > 0)
    stop("Missing columns in sim_results: ", paste(missing_sim, collapse = ", "))
  
  expected_meta <- config$simulation$output_format$metadata
  missing_meta  <- setdiff(expected_meta, names(metadata))
  if (length(missing_meta) > 0)
    warning("Optional metadata columns absent (no SD/FD data): ",
            paste(missing_meta, collapse = ", "))
  
  sim_players  <- unique(sim_results$Player)
  meta_players <- metadata$Player
  extra        <- setdiff(sim_players, meta_players)
  if (length(extra) > 0)
    stop("Players in sim_results not found in metadata: ", paste(extra, collapse = ", "))
  
  return(TRUE)
}