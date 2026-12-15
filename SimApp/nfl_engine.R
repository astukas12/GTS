# =============================================================================
# nfl_engine.R -- NFL, DraftKings + FanDuel, classic + showdown
# -----------------------------------------------------------------------------
# SIMULATE A REAL SUNDAY, THEN DEAL IT OUT. Every simulated game here is an
# actual historical NFL game -- BOTH TEAMS, as played -- drawn from a pool of
# 2021-2025 REG games plus 2026 to date (nfl_pool_seasons()), matched on both
# teams' pre-game profiles and calibrated to the market. Its completions, designed runs, sacks and field
# goals are dealt to this slate's players one event at a time.
#
# Because events are DEALT rather than shared out, player totals sum to the team
# line by construction -- there is no reconciliation step in this file. Blowout
# substitution needs no model: the sampled game carries its own score, so a
# flattened backfield arrives already correlated with the margin that caused it.
#
# NO ERA LOGIC HERE. The event pool (slim_<year>_era.rds) is already detrended
# to 2026-equivalent units at build time (GTS/NFL/R/build_templates.R, BUILD
# QUEUE part 1). The engine reads it raw and carries no era knob. The pool it
# draws from is correct by construction.
#
# PLATFORM-NEUTRAL SIM, SCORING AT THE END. The deal produces raw stat lines
# (pass / rush / rec yards, TDs, receptions, carries, sack yards, INT, the DST
# components, kicking). Scoring is a separate layer: nfl_score_lines(A, "DK")
# is full PPR (1.0 / rec) with the yardage bonuses and a DST slot; "FD" is half
# PPR (0.5 / rec), no bonuses, a K slot. TD and yardage values are shared.
#
# CLASSIC vs SHOWDOWN: the SAME sim. Showdown is one game; classic loops the
# two-team core over N games in a shared SimID space. The CPT (DK) / MVP (FD)
# 1.5x multiplier is the optimiser's job -- this engine emits the UTIL score.
# Kicker + DST are eligible in showdown on both sites.
#
# WHAT THE SHEET SUPPLIES, AND NOTHING ELSE (see GTS/NFL/R/slate_sheet.R):
#   pass_share    who throws (and takes the drawn game's interceptions)
#   0-2 / 3-7 / 8-15 / 16-30 / 31+
#                 P(he caught it | the catch went that far). One column per
#                 completion-yardage band, each summing to 1 down the team.
#                 THIS is the deal -- no likelihood, no tilt, no league mix.
#   rz_tgt_share  P(he is the target | the completion was inside the 20). A
#                 SECOND player vector, dealt against only for rz events. Blank
#                 = the positional multiplier (TE 1.25 / RB 1.01 / WR 0.91).
#   carry_usage   P(handed any given NORMAL designed carry). Sums to 1. For the QB
#                 this is his share of DESIGNED runs only (sneaks, options, draws) --
#                 NOT his scrambles or kneel-downs, which he gets from the drawn game
#                 (see "QB-ROUTED RUNS" below). A market rush line counts all three,
#                 so a sheet builder must take the routed volume off it first.
#   sy_share      P(handed a short-yardage carry: dn>=3 & dist<=2). Blank = carry_usage.
#   gl_share      P(handed a goal-line carry: ytg<=3). Blank = carry_usage.
#   kicker / punt_returner / kick_returner / dst   one name / identity each
#   pys_target    the pass-yard share of scrimmage to ASK THE POOL for
#
# WHAT COMES FROM THE DRAWN GAME AND TAKES NO INPUT: passing yards, attempts,
# interceptions (read off the opponent's drawn defensive box), field goal
# distances and results, every DST counting stat, points allowed, team fumbles
# lost. Each was tested for player signal and found to have little or none
# (QB INT split-half 0.125, kicker FG% -0.04, README "Turnovers and kicking").
#
# QB-ROUTED RUNS (27 Sep 2026). The pool tags every run `kneel` / `scramble`
# (GTS/NFL/R/build_templates.R). Those go to the team's PASSER -- the QB who
# takes the passing line -- with their real yardage and TDs, and never through
# the carry shares; only designed runs are dealt by carry_usage / sy / gl. Before
# this, a drawn game's ~2.0 scrambles + ~0.8 kneels a team-game were dealt by
# share, mostly onto the lead back (W3 Sunday at 10k: Gibbs 22.1 carries vs an
# 18.5 line; Goff 1.4 carries vs a real ~2.5-3.5), and each kept its yardage, so
# backs took kneels at -1 and scrambles at +5-8. Readbacks: car_qr / cyds_qr.
# SCRAMBLE THINNING (27 Sep 2026, later). A drawn scramble belongs to the DRAWN
# QB; a pocket QB inherited ~2 a game he does not make (Goff P(over 0.5 rush yd)
# .77 vs a .45 market). The game tab's scr_rate_away / scr_rate_home (the sheet
# QB's scrambles per dropback) against each drawn scramble's scr_rate (its
# scrambler's, stamped at build time): keep it with p = min(1, sheet / drawn).
# A dropped scramble is DELETED -- a throwaway, not a carry for anyone; team
# rush yards fall by its yardage, points stay the drawn game's. Scramble TDs are
# never dropped. Kneels are never thinned (game state, not the QB). Blank rate
# or untagged data -> no thinning, and no random draws, so the path is identical.
# BACKWARD COMPATIBLE: era files without the tags deal every run by share, as
# before -- and a sheet built for that contract (QB carry_usage = share of ALL
# runs) should not be run on tagged data, or the QB takes his scrambles twice.
#
# SACKS have no offensive-side effect: a sacked QB loses nothing here (rushing
# and passing lines are untouched), and the only sack scoring is +1 per sack to
# the opponent DST, credited from that team's drawn defensive box.
#
# TOUCHDOWNS ARE NEVER ALLOCATED. A TD is a property of the catch or the carry
# that gets dealt. Whoever receives the end-zone event scores. Return TDs come
# from the drawn game's defensive box and credit BOTH the DST row and the
# designated returner (the same event, two rosters -- never a second draw).
#
# DATA: NFL_DATA_DIR / NFL_DB_DIR below. ~1.7MB of rds, built by GTS/NFL/R out
# of play-by-play that never ships. See nfl_data_dir() for the search order.
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

# ---- where the pool lives ---------------------------------------------------
# Search order, first hit wins:
#   1. options(nfl.data_dir = ...) / options(nfl.db_dir = ...)   -- the test sets this
#   2. SimApp/nfl_data/  (relative)                              -- future packaging (part 12)
#   3. the GTS/NFL working tree                                  -- dev fallback
nfl_data_dir <- function() {
  o <- getOption("nfl.data_dir")
  if (!is.null(o) && dir.exists(o)) return(o)
  if (dir.exists("nfl_data") && file.exists(file.path("nfl_data", "slim_2025_era.rds")))
    return("nfl_data")
  "C:/Users/astuk/OneDrive/Documents/GTS/NFL/data"
}
nfl_db_dir <- function() {
  o <- getOption("nfl.db_dir")
  if (!is.null(o) && dir.exists(o)) return(o)
  if (dir.exists("nfl_data") && file.exists(file.path("nfl_data", "nfl_dst_box.rds")))
    return("nfl_data")
  "C:/Users/astuk/OneDrive/Documents/GTS/NFL/db"
}

# The pool's seasons are whatever era files the data dir holds -- 2021-2025, plus
# 2026 once the weekly refresh (GTS/NFL/R/weekly_refresh.R) has shipped it. Read
# at run time, not source time, because nfl_data_dir() depends on options and the
# working directory. Never hard-code the list: a refreshed nfl_data/ with a
# hard-coded 2021:2025 here silently ignores every current-season game.
nfl_pool_seasons <- function() {
  f <- list.files(nfl_data_dir(), pattern = "^slim_[0-9]{4}_era\\.rds$")
  s <- sort(as.integer(sub("^slim_([0-9]{4})_era\\.rds$", "\\1", f)))
  if (!length(s)) stop("nfl_pool_seasons: no slim_<year>_era.rds in ", nfl_data_dir())
  s
}

# =============================================================================
# CONSTANTS -- every one measured on 2021-2025 REG (GTS/NFL, parts 1-9)
# =============================================================================

# Event kind codes, as build_templates.R writes them (identical to CFB).
NFL_EVT_SACK <- 1L; NFL_EVT_FG <- 2L; NFL_EVT_RUN <- 3L; NFL_EVT_CMP <- 4L

# Six pool dimensions, same SET as CFB. LEVEL = total, absp (the market).
# COMPOSITION = each side's pass rate and pass share of scrimmage yards. NFL
# teams are ~3x more alike on composition than CFB teams, so market leans wider:
# 1.5 / 0.7 vs CFB's 1.4 / 1.0. Re-fit on the LOO backtest is BUILD QUEUE part 4.
NFL_POOL_DIMS      <- c("total", "absp", "fO_pr", "fO_pys", "dO_pr", "dO_pys")
NFL_POOL_W         <- c(1.5, 1.5, 0.7, 0.7, 0.7, 0.7)
NFL_POOL_BW        <- 0.9

# The two REAL pass-yard dims (the QB lines on the sheet's game tab), appended when at least
# one side of a game has a posted line -- see run_nfl_simulation. Weighted
# like total/absp (real market data), not like the 0.7 style dims. Measured
# on the W1 Sunday 24-QB check: delivers the ask within ~1-2 yards on normal
# games with NO extra ESS relaxation (rung stays 0), and still converges
# close on the hard-total games that already relaxed before this existed.
NFL_POOL_DIMS_PYDS <- c(NFL_POOL_DIMS, "fpass_yds", "dpass_yds")
NFL_POOL_W_PYDS    <- c(NFL_POOL_W, 1.2, 1.2)
# TEAM COMPLETIONS (27 Sep 2026, W3 Sunday sign-off). Pass yards alone let the pool
# hit the QB's yardage line through the WRONG kind of game -- fewer, longer
# completions plus extra carries: PIT drew ~26 team carries vs ~20 the market
# implies, 20.1 completions vs a 22.5 line, and every lead back ran 60-70% over his
# attempt line (Gibbs, Warren, Brown) while BAL ran the other way. Points + pass
# yards + completions together pin the offense's SHAPE, so carries follow. Sourced
# from the same Pinnacle board ("Total Pass Completions"), per side, same fallback
# to the pool median when a QB has no line. options(nfl.target_cmp = FALSE) turns
# it off -- the path is then identical to before (the A/B switch).
NFL_POOL_DIMS_CMP  <- c("fcmp", "dcmp")
NFL_POOL_W_CMP     <- c(1.2, 1.2)
# TEAM CARRIES (1 Oct 2026, TNF PIT@CLE). Completions did not make carries follow:
# PIT still drew 26.4 team carries vs 21-23 real and ~22.5 board-implied, so Warren
# ran 58% over his attempt line and Rodgers' TD passes sat at 33% vs 38%. The pool
# already delivered PIT's attempts (34.8 vs a 34.6 ask) -- the surplus was PLAYS.
# The sheet's game tab may carry car_target_away / car_target_home: the team's ALL
# runs (designed + scrambles + kneels -- the pool's `carries`), from the board.
# PER SIDE and OPT-IN: a dim is added only for a side with a target, so a sheet with
# neither column runs exactly as before. Relaxed first on the ESS ladder (style
# tier), ahead of total / spread / passing. Caution: fcarries and dcarries correlate
# -0.54 in the pool, so a one-side ask moves the other side's carries the other way
# (PIT 27 -> 24.5 took CLE 26.9 -> 28.7); asking both low on a low total can stall.
# The balanced matcher builds its own asks and ignores these dims.
NFL_POOL_W_CAR     <- 1.2
NFL_POOL_W_H1      <- c(1.5, 0.7)   # 2H pool only: halftime margin, first-half points
NFL_ESS_FLOOR      <- 150
NFL_ESS_HARDFLOOR  <- 60

# WHICH POOL MATCHER. "kernel" = nfl_calibrate_target + nfl_pool_weights_guarded
# (shipped). "balanced" = nfl_pool_weights_balanced, candidate B4 of the test 5
# matcher bake-off (GTS Review/engine/nfl_deep_dive.md, section 6): market exact
# by entropy balancing + each side's RB YPC matchup prior at half strength.
# options(nfl.pool_matcher = "balanced") switches one run; default stays kernel
# until the build-side A/B says flip.
NFL_POOL_MATCHER   <- "kernel"
# which one a run uses: options(nfl.pool_matcher) first, then the environment
# variable GTS_NFL_POOL_MATCHER (an operator's machine, e.g. ~/.Renviron -- the
# app and the headless reviews then agree), then the shipped default.
nfl_pool_matcher <- function() {
  m <- getOption("nfl.pool_matcher")
  if (is.null(m) || !nzchar(m)) m <- Sys.getenv("GTS_NFL_POOL_MATCHER", "")
  if (!nzchar(m)) m <- NFL_POOL_MATCHER
  m
}
NFL_EB_BWS         <- c(0.9, 1.1, 1.3, 1.6, 2.0, 2.5, 3.2)
NFL_EB_YPC_ALPHA   <- 0.5
NFL_RB_YPC_MIN_CAR <- 10L
# THE RB RUSHING ASK (test 5, part 5): a fourth balancing group, each side's team
# RB/FB rushing yards, exact, after YPC and the prop lines. Target = the lined RBs'
# Pinnacle rushing-yard lines summed, x NFL_RUSH_MM (2021-25 RB mean/median, a
# median line -> a mean), / the lined RBs' share of the side's RB carry_usage on
# the sheet; under NFL_RUSH_MIN_COV of the carries lined, that side asks nothing.
# Balanced path only, OFF by default: options(nfl.balanced_rush = TRUE), else the
# environment variable GTS_NFL_BALANCED_RUSH (1/true/yes). Promote at |t| >= 2.
NFL_RUSH_MM        <- 1.06
NFL_RUSH_MIN_COV   <- 0.40
nfl_balanced_rush <- function() {
  o <- getOption("nfl.balanced_rush")
  if (!is.null(o)) return(isTRUE(as.logical(o)))
  tolower(Sys.getenv("GTS_NFL_BALANCED_RUSH", "")) %in% c("1", "true", "yes")
}

# Completion yardage bands + the league's own mix, era-adjusted pool.
NFL_BAND_EDGES     <- c(-Inf, 2, 7, 15, 30, Inf)
NFL_BAND_COLS      <- c("0-2", "3-7", "8-15", "16-30", "31+")
NFL_BAND_MID       <- c(0, 5, 11, 22, 45)
NFL_LEAGUE_BAND_MIX<- c(0.1118, 0.3299, 0.3435, 0.1688, 0.0460)

# Per-position 5-band base mix -- fallback for an untyped catcher / an empty band.
NFL_BASE_MIX <- list(
  WR = c(.079, .300, .360, .187, .074),
  TE = c(.090, .330, .350, .180, .050),
  RB = c(.210, .360, .290, .105, .035))

# Backfield latent draw: Dirichlet(a0 * carry_usage) once per simulated game,
# NORMAL carries only. NFL carries run 4.08x multinomial (CFB 2.78x) on fewer
# carries a game -- both push a0 well below CFB's 30. Tuned to the 4.08x
# headline on 8,000 pool draws (PART5_SHARE_CURVES_REPORT.md).
NFL_CARRY_A0 <- 6.5

# Catch dispersion: a mild per-(sim,band) Dirichlet jitter, NEW for NFL (CFB
# dealt flat). NFL receptions run ~1.15-1.33x multinomial; a0 = 60 lands
# realised total-reception dispersion ~1.17x. a0 = Inf collapses to flat.
NFL_CATCH_A0 <- 60

# Blank-fallback red-zone positional multiplier on open-field target share.
NFL_RZ_POS_FACTOR <- c(WR = 0.91, TE = 1.25, RB = 1.01)

# Per-touch fumble-lost weights, CARRIED FROM CFB (9,932 team-games) pending an
# NFL re-measure (BUILD QUEUE part 14 / open item #8). The QB's is ~4x a back's
# because his come from sacks and snaps; his weight rides on dropbacks. The
# drawn game supplies the COUNT (opponent defensive box); this only spreads it.
NFL_FUM_RATE <- c(QB = .0244, WR = .0078, TE = .0078, RB = .0056, K = 0, DST = 0)

# =============================================================================
# DK / FD SCORING TABLES
# -----------------------------------------------------------------------------
# TD and yardage values are shared. What differs: reception weight (DK 1.0 /
# FD 0.5) and the fumble-lost penalty (DK -1 / FD -2). The 300-pass / 100-rush /
# 100-rec game bonuses are +3 on BOTH sites.
#
# FANDUEL TABLE -- reconciled against FanDuel's live "Rules & Scoring" panel
# for the Week-1 NE @ SEA slate (Sept 2026). Confirmed there: the +3 yardage
# bonuses (AnyFLEX tier; 4.5 at MVP = flat 1.5x), fumble lost = -2, FG bands
# 0-39 / 40-49 / 50+ -> 3 / 4 / 5, reception 0.5, XP made = 1. FanDuel's panel
# shows no missed-XP penalty; xp_miss = -1 is kept but stays dormant (v1
# approximates XP made = offensive TD count, so no misses are generated).
# =============================================================================
NFL_SCORE <- list(
  DK = list(
    pass_yd = 0.04, pass_td = 4, interception = -1, pass_300 = 3,
    rush_yd = 0.10, rush_td = 6, rush_100 = 3,
    rec = 1.0, rec_yd = 0.10, rec_td = 6, rec_100 = 3,
    fumble_lost = -1, return_td = 6,
    xp = 1, xp_miss = 0),
  FD = list(
    pass_yd = 0.04, pass_td = 4, interception = -1, pass_300 = 3,
    rush_yd = 0.10, rush_td = 6, rush_100 = 3,
    rec = 0.5, rec_yd = 0.10, rec_td = 6, rec_100 = 3,
    fumble_lost = -2, return_td = 6,
    xp = 1, xp_miss = -1))

# DST points-allowed tier -- identical on DK and FD (README "Scoring").
nfl_dst_pa_tier <- function(pa) {
  data.table::fifelse(pa <= 0, 10,
    data.table::fifelse(pa <= 6, 7,
    data.table::fifelse(pa <= 13, 4,
    data.table::fifelse(pa <= 20, 1,
    data.table::fifelse(pa <= 27, 0,
    data.table::fifelse(pa <= 34, -1, -4))))))
}

# DST fantasy points. Sack +1, INT +2, fumble recovery +2, TD (any) +6,
# safety +2, blocked kick +2, plus the PA tier. Same on both sites.
nfl_dst_score <- function(x, half = FALSE) {
  g <- function(nm) { v <- x[[nm]]; if (is.null(v)) 0 else data.table::fifelse(is.na(v), 0, v) }
  g("def_sacks") * 1 + g("def_int") * 2 + g("def_fum_rec") * 2 +
    g("def_td") * 6 + g("def_safety") * 2 + g("def_block") * 2 +
    # DK in-game showdown (2H) points-allowed tiers: 0 = 7, 1-6 = 4, 7-13 = 1, 14-20 = 0, 21-27 = -1, 28+ = -4
    if (half) c(7, 4, 1, 0, -1, -4, -4)[findInterval(g("pa"), c(-Inf, 1, 7, 14, 21, 28, 35))] else nfl_dst_pa_tier(g("pa"))
}

# =============================================================================
# SMALL HELPERS
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
nfl_num <- function(x) { x <- suppressWarnings(as.numeric(x)); data.table::fifelse(is.na(x), 0, x) }
nfl_ess <- function(w) { w <- w / sum(w); 1 / sum(w^2) }

# band index 1..5 for a completion yardage (matches build_templates.R::band_of).
nfl_band_of <- function(y) as.integer(cut(y, NFL_BAND_EDGES, labels = FALSE, right = TRUE))

# DK / FD field-goal points by attempt. Distance = yards_to_goal + 17 (10 for
# the end zone, 7 for the snap). Bands 0-39 / 40-49 / 50+ -> 3 / 4 / 5, same on
# both sites. Take the makes as they happened -- do not re-roll.
nfl_fg_points <- function(ytg) { d <- ytg + 17
  data.table::fifelse(d < 40, 3, data.table::fifelse(d < 50, 4, 5)) }

# Per-game Dirichlet winners, vectorised (inverse-CDF over a cumulative
# n_sims x nP weight matrix). Within a simulated game every event dealt through
# one call shares a single Dirichlet(a0 * base_p) draw -- this is what creates
# the game-to-game "featured or not" swing. a0 = Inf -> plain multinomial.
nfl_dirichlet_winners <- function(sim_idx, base_p, a0, n_sims) {
  nP <- length(base_p)
  if (nP == 1L) return(rep(1L, length(sim_idx)))
  if (!length(sim_idx)) return(integer(0))
  if (!is.finite(a0))
    return(sample.int(nP, length(sim_idx), replace = TRUE, prob = base_p))
  g <- matrix(stats::rgamma(n_sims * nP,
                            shape = rep(pmax(a0 * base_p, 1e-6), each = n_sims)),
              nrow = n_sims, ncol = nP)
  g <- g / rowSums(g)
  for (j in 2:nP) g[, j] <- g[, j - 1L] + g[, j]
  u <- stats::runif(length(sim_idx))
  wv <- rep(1L, length(sim_idx))
  for (j in seq_len(nP - 1L)) wv <- wv + (g[cbind(sim_idx, j)] < u)
  wv
}

# PER-BACK YARDS PER CARRY (5 Oct 2026). Without it every back is dealt the same mix of real runs, so every back
# averages the team's yards per carry. The sheet's optional player column `ypc_target` (the book's yards / attempts,
# written by the build) leans the ordinary runs: a back above the team's level is a bit more likely to be handed
# the longer ones. Team yards cannot change -- every run is still dealt exactly once to someone -- and each back's
# lean is normalised so his carry count stays put. Damped: each back moves NFL_YPC_DAMP of the way from the team's
# level to his target. Single-game swings stay real: the runs are the drawn game's own. A back with no target
# (blank) has no lean; a team with no targets never reaches this function.
NFL_YPC_DAMP <- 0.7
nfl_tilted_winners <- function(sim_idx, yds, base_p, a0, n_sims, ypc, ref, damp = NFL_YPC_DAMP) {
  nP <- length(base_p)
  if (nP == 1L || !length(sim_idx)) return(nfl_dirichlet_winners(sim_idx, base_p, a0, n_sims))
  y  <- as.numeric(yds); y[!is.finite(y)] <- 0
  ez <- pmin(pmax(y, -5), 25); ez <- ez - mean(ez)      # winsorised: a 70-yard run must not dominate the lean
  mu <- mean(y)
  ok <- is.finite(ypc) & ypc > 0 & is.finite(ref) & ref > 0
  tgt <- mu * ifelse(ok, 1 + damp * (ypc / ref - 1), 1)
  lam <- vapply(seq_len(nP), function(j) {
    if (!ok[j]) return(0)
    f <- function(l) { e <- exp(l * ez); sum(y * e) / sum(e) - tgt[j] }
    lo <- -0.4; hi <- 0.4
    if (f(lo) * f(hi) > 0) return(if (abs(f(lo)) < abs(f(hi))) lo else hi)
    stats::uniroot(f, c(lo, hi), tol = 1e-7)$root
  }, numeric(1))
  M <- vapply(lam, function(l) mean(exp(l * ez)), numeric(1))
  g <- if (is.finite(a0)) {
    gg <- matrix(stats::rgamma(n_sims * nP, shape = rep(pmax(a0 * base_p, 1e-6), each = n_sims)),
                 nrow = n_sims, ncol = nP)
    gg / rowSums(gg)
  } else matrix(base_p / sum(base_p), n_sims, nP, byrow = TRUE)
  W <- g[sim_idx, , drop = FALSE] * exp(outer(ez, lam)) / rep(M, each = length(sim_idx))
  W <- W / rowSums(W)
  for (j in 2:nP) W[, j] <- W[, j - 1L] + W[, j]
  u <- stats::runif(length(sim_idx))
  wv <- rep(1L, length(sim_idx))
  for (j in seq_len(nP - 1L)) wv <- wv + (W[, j] < u)
  wv
}

# =============================================================================
# QB PROP LINES -- FROM THE SHEET ONLY (5 Oct 2026)
# -----------------------------------------------------------------------------
# The pool target for team pass-yard LEVEL and completions (fpass_yds / dpass_yds, fcmp / dcmp, see
# nfl_calibrate_target) is the QB's Pinnacle line, written onto the game tab by the build
# (pyds_line_* / cmp_line_* / props_source; GTS/NFL/R/props_on_sheet.R). The live Pinnacle fetch that used
# to live here is gone: it made a re-sim depend on when it ran. nfl_props_from_table() below stays for
# GTS scripts that hand the engine a saved board (RB rushing lines for the balanced matcher).
# =============================================================================

# A prop TABLE (player, stat, line -- Pinnacle's stat names) -> the object the
# engine takes as `.props`: the pass-yard lines, with the completions lines riding
# along as attr "cmp" and the rushing-yard lines as attr "rush" (the balanced
# matcher's RB rushing ask, nfl_rush_target). Kept as attributes so every existing
# caller that reads `props[player == qb, line]` for pass yards is unchanged. Shared
# by the SimApp fetch above and the GTS/NFL review / TD-layer scripts (they read a
# saved board).
nfl_props_from_table <- function(tbl) {
  if (is.null(tbl) || !nrow(tbl)) return(NULL)
  tbl <- as.data.table(tbl)
  py <- unique(tbl[stat == "Passing Yards", .(player, line)], by = "player")
  cm <- unique(tbl[stat == "Pass Completions", .(player, line)], by = "player")
  ry <- unique(tbl[stat == "Rushing Yards", .(player, line)], by = "player")
  if (!nrow(py) && !nrow(cm)) return(NULL)
  setattr(py, "cmp", if (nrow(cm)) cm else NULL)
  setattr(py, "rush", if (nrow(ry)) ry else NULL)
  py
}

# the QB's completions line from `.props`' "cmp" attribute; NA when absent
nfl_qb_cmp_line <- function(qb, props) {
  if (is.null(props)) return(NA_real_)
  nfl_qb_pass_line(qb, attr(props, "cmp"))
}

# Exact match first (Pinnacle spells all 24 W1 Sunday starters verbatim as of
# 13 Sep 2026), then an accent/punctuation-insensitive fallback for whatever
# doesn't match cleanly in a later week.
nfl_qb_pass_line <- function(qb, props) {
  if (is.null(props) || is.na(qb) || !nzchar(qb)) return(NA_real_)
  hit <- props[player == qb, line]
  if (length(hit)) return(hit[1])
  # suffix-blind too (5 Oct 2026): Pinnacle "Michael Penix" vs the sheet's "Michael Penix Jr." missed, and ATL's
  # pass-yard / completions asks went NA. nfl_name_key is the key the RB rushing match already uses.
  hit <- props[nfl_name_key(player) == nfl_name_key(qb), line]
  if (length(hit)) hit[1] else NA_real_
}

# =============================================================================
# POOL MATCHING  (inlined from GTS/NFL/R/build_pool.R -- CFB's mechanism)
# =============================================================================

# One row per GAME: favourite side (f*) and underdog side (d*), priors + outcomes.
nfl_pool_frame <- function(seasons = nfl_pool_seasons()) {
  P <- readRDS(file.path(nfl_data_dir(), "nfl_profiles_with_priors.rds")); setDT(P)
  P <- P[season %in% seasons & !is.na(spread) & !is.na(total)]
  P[, is_fav := (is_home & spread > 0) | (!is_home & spread < 0)]   # + spread = home favoured
  P <- P[, if (.N == 2 && sum(is_fav) == 1) .SD, by = game_id]

  side <- function(d, pre) {
    s <- d[, .(game_id, team, season, total, absp = abs(spread), neutral,
               O_pr = pri_pass_rate, O_pys = pri_pyd_share,
               D_pr = pri_d_pr,      D_pys = pri_d_pys,
               points, yds,
               cmp, pass_yds, pass_td, carries, rush_yds, rush_td, sacks, sack_yds)]
    nm <- setdiff(names(s), c("game_id", "season", "total", "absp", "neutral"))
    setnames(s, nm, paste0(pre, nm)); s
  }
  Fs <- side(P[is_fav == TRUE],  "f")
  Ds <- side(P[is_fav == FALSE], "d")[, .SD, .SDcols = !c("season", "total", "absp", "neutral")]
  G  <- merge(Fs, Ds, by = "game_id")
  # second-half pool only (the profiles carry the halftime state, favourite's view)
  if ("h1_margin" %in% names(P)) G <- merge(G, P[is_fav == TRUE, .(game_id, h1marg = h1_margin, h1tot = h1_total)], by = "game_id")
  G[, `:=`(pts_sum = fpoints + dpoints, margin = fpoints - dpoints)]
  setnames(G, c("fpoints", "dpoints"), c("ptsF", "ptsD"))
  G[complete.cases(G[, ..NFL_POOL_DIMS])]
}

nfl_wmean <- function(v, w) { ok <- is.finite(v)
  if (!any(ok)) return(NA_real_); sum(v[ok] * w[ok]) / sum(w[ok]) }

# Raw kernel weights over the pool. Soft weights only -- no hard filters.
# `dims` defaults to the base 6-dim set -- passing a longer `dims` (with a
# matching-length `weights`) is how a caller opts into extra kernel inputs
# (see nfl_calibrate_target below) without changing anyone else's behaviour.
nfl_pool_weights <- function(G, target, bw = NFL_POOL_BW, weights = NFL_POOL_W,
                             dims = NFL_POOL_DIMS) {
  tgt <- unlist(target)[dims]
  if (anyNA(tgt)) stop("pool target missing: ",
                       paste(dims[is.na(tgt)], collapse = ", "))
  M  <- as.matrix(G[, ..dims])
  mu <- colMeans(M); sg <- apply(M, 2, sd)
  Mz <- sweep(sweep(M, 2, mu, "-"), 2, sg, "/")
  tz <- (tgt - mu) / sg
  d2 <- rowSums(sweep((sweep(Mz, 2, tz, "-"))^2, 2, weights, "*"))
  w  <- exp(-d2 / (2 * bw^2)); w[!is.finite(w)] <- 0
  if ("pool_mult" %in% names(G)) w <- w * G$pool_mult     # opt-in game weighting (low_fg_wt)
  w <- w / sum(w)
  list(w = w, ess = nfl_ess(w), n = nrow(G), bw = bw, weights = weights, dims = dims)
}

# LOW FIELD-GOAL GAMES (26 Nov 2026, KC@BUF in rain and 20+ mph wind). Opt-in per game: the game tab's low_fg_wt
# multiplies the base weight of every pool game in which BOTH teams together made NFL_LOW_FG_MAX field goals or fewer.
# It goes on the BASE weights, so the market total / spread / QB lines are still delivered by the calibration on top.
# Blank, 1 or a missing column = no column added, and the run is exactly as before. Kicker points are the drawn game's
# own field goals, so this is the lever for a bad-weather kicking game (on KC@BUF at 3: kickers about -1 DK point).
NFL_LOW_FG_MAX    <- 2L
NFL_LOW_FG_WT_CAP <- 10

nfl_pool_add_low_fg <- function(G, wt, seasons = nfl_pool_seasons()) {
  made_by_game <- rbindlist(lapply(seasons, function(y) {
    x <- readRDS(file.path(nfl_data_dir(), sprintf("slim_%d_era.rds", y))); setDT(x)
    x[, .(made = sum(kind == NFL_EVT_FG & made == 1L, na.rm = TRUE)), by = game_id]
  }))
  m <- made_by_game$made[match(G$game_id, made_by_game$game_id)]
  G <- copy(G)
  G[, pool_mult := fifelse(!is.na(m) & m <= NFL_LOW_FG_MAX, min(max(wt, 1), NFL_LOW_FG_WT_CAP), 1)]
  G[]
}

# Damped fixed point delivering a market quantity as the POOL'S OWN WEIGHTED
# MEAN, not just a fixed kernel-centre guess. Originally total/absp only;
# style targets were "your read on the teams, not something to solve for."
# That was wrong for pys specifically -- fO_pr/dO_pr sit at the pool median
# (fixed, a composition-matching dim, not delivered) and are correlated with
# fO_pys/dO_pys, so pinning pr drags every pys ask back toward the middle:
# asked range 0.56-0.72, realised 0.62-0.69 (ISSUES #10, the 24-QB passing
# check). fO_pys/dO_pys correct the SAME way total/margin do.
#
# That alone did not close the gap: pys is a RATIO (pass/(pass+rush)), and
# its weighted mean landing on the ask does not constrain the weighted mean
# of the LEVEL (pass yards) to move with it -- different games hit the same
# ratio at very different yardage totals. Measured on the real 24-QB check:
# fixing the ratio moved Love's game pys from 0.655 to 0.641 (right on the
# 0.64 ask) while the pool's weighted-mean pass YARDS for that side moved
# only 226->224 against a -23 line gap. So fpass_yds/dpass_yds (the pool's
# own real yardage columns, already present -- no new columns needed) are a
# SECOND delivered quantity, targeted off the real Pinnacle prop line, not
# an estimate. Real lines always.
#
# ADDITIVE: each block below only activates when the caller supplies the
# matching market/target/dims entries. Omit them all (as every call site
# did before this) and behaviour is byte-identical to before. Ported
# verbatim from CFB, extended for NFL.
nfl_calibrate_target <- function(G, target, market, bw = NFL_POOL_BW,
                                 weights = NFL_POOL_W, dims = NFL_POOL_DIMS,
                                 iters = 12, damp = 0.8) {
  tg <- target

  # Each deliverable: the name in `target`/`dims` (`nm`), the matching key in
  # `market` (`mkt` -- total/absp's real-world names don't match their
  # target names: "absp" targets the kernel, "margin" is the market's name
  # for the same quantity), the pool column whose weighted mean must land on
  # market[[mkt]], and a tolerance on that quantity's OWN scale (points, a
  # 0-1 share, or yards -- not one constant).
  deliver <- list(list(nm = "total", mkt = "total",  col = "pts_sum", tol = 0.05),
                  list(nm = "absp",  mkt = "margin", col = "margin",  tol = 0.05))
  have_pys <- !is.null(market$fO_pys) && !is.null(market$dO_pys)
  if (have_pys)
    deliver <- c(deliver, list(list(nm = "fO_pys", mkt = "fO_pys", col = "fO_pys", tol = 0.005),
                               list(nm = "dO_pys", mkt = "dO_pys", col = "dO_pys", tol = 0.005)))
  # Independent per side: a backup QB with no posted line yet is common and
  # should not block delivering the OTHER side's real line.
  if (!is.null(market$fpass_yds))
    deliver <- c(deliver, list(list(nm = "fpass_yds", mkt = "fpass_yds", col = "fpass_yds", tol = 1)))
  if (!is.null(market$dpass_yds))
    deliver <- c(deliver, list(list(nm = "dpass_yds", mkt = "dpass_yds", col = "dpass_yds", tol = 1)))
  if (!is.null(market$fcmp))
    deliver <- c(deliver, list(list(nm = "fcmp", mkt = "fcmp", col = "fcmp", tol = 0.1)))
  if (!is.null(market$dcmp))
    deliver <- c(deliver, list(list(nm = "dcmp", mkt = "dcmp", col = "dcmp", tol = 0.1)))
  # team carries (NFL_POOL_W_CAR) -- only for a side the sheet gave a target
  if (!is.null(market$fcarries))
    deliver <- c(deliver, list(list(nm = "fcarries", mkt = "fcarries", col = "fcarries", tol = 0.2)))
  if (!is.null(market$dcarries))
    deliver <- c(deliver, list(list(nm = "dcarries", mkt = "dcarries", col = "dcarries", tol = 0.2)))
  bounds <- lapply(deliver, function(d) range(G[[d$col]], na.rm = TRUE))

  # fO_pr/dO_pr TRACK the pys kernel-centre via the pool's own pr~pys fit,
  # rather than sitting frozen at the slate-wide median. Walking pys to an
  # extreme while pr stays at the median asks the pool for a (extreme pys,
  # median pr) combination that barely exists (the two are correlated in
  # real games), which cost ESS for no accuracy benefit -- measured on the
  # W1 Sunday asks, forcing that combination relaxed the ESS ladder 2-4
  # rungs on ordinary games. Letting pr move WITH pys asks for the
  # combination the pool actually has plenty of.
  pr_of <- function(pys, side) {
    py <- G[[paste0(side, "_pys")]]; pr <- G[[paste0(side, "_pr")]]
    b  <- stats::cov(pr, py) / stats::var(py); a <- mean(pr) - b * mean(py)
    a + b * pys
  }
  if (have_pys) { tg$fO_pr <- pr_of(tg$fO_pys, "fO"); tg$dO_pr <- pr_of(tg$dO_pys, "dO") }

  for (k in seq_len(iters)) {
    w <- nfl_pool_weights(G, tg, bw = bw, weights = weights, dims = dims)$w
    diffs <- vapply(deliver, function(d) market[[d$mkt]] - nfl_wmean(G[[d$col]], w), 0)
    if (anyNA(diffs)) break
    if (all(abs(diffs) < vapply(deliver, `[[`, 0, "tol"))) break
    for (i in seq_along(deliver)) {
      d <- deliver[[i]]
      tg[[d$nm]] <- min(max(tg[[d$nm]] + damp * diffs[i], bounds[[i]][1]), bounds[[i]][2])
    }
    if (have_pys) { tg$fO_pr <- pr_of(tg$fO_pys, "fO"); tg$dO_pr <- pr_of(tg$dO_pys, "dO") }
  }
  r <- nfl_pool_weights(G, tg, bw = bw, weights = weights, dims = dims)
  out <- list(target = tg, ess = r$ess, iters = k,
             total = nfl_wmean(G$pts_sum, r$w), margin = nfl_wmean(G$margin, r$w))
  for (d in deliver) out[[d$nm]] <- nfl_wmean(G[[d$col]], r$w)
  out
}

# THE ESS GUARD -- relax or refuse, never warn-and-proceed. Ladder: composition
# widens first, bandwidth next, market last; re-calibrate at every rung; stop at
# the first rung >= floor; refuse (stop()) if the ladder is spent below the hard
# floor. Ported from GTS/NFL/R/build_pool.R.
#
# Rungs are built BY NAME off `dims`, not fixed-length numeric vectors -- a
# name absent from `dims` (e.g. fpass_yds/dpass_yds when the caller didn't
# ask for yardage delivery) is a no-op, so the ladder is byte-identical to
# the original 6-dim version whenever the caller doesn't opt into the extra
# dims. fpass_yds/dpass_yds relax alongside total/absp (the "mkt" tier) --
# they are real market data too, not a composition read, so they get the
# same late-relax protection.
#
# TAIL-ASK REORDER (17 Sep 2026, DET@BUF 54.5-total TNF showdown). Diagnosed
# live: the guard refused at ESS 36-40 (hard floor 60) even with fully
# neutral composition -- the total itself (54.5, ~2.3 pool-SD out, the 99th
# pctile) was the whole distance driver, and the DEFAULT ladder wastes its
# first three rungs discounting composition, which measurably does nothing
# when composition isn't the problem (rungs 1-3 moved ESS 1.2 -> 2.7; only bw
# widening + a market-weight discount -- rungs 4-7 -- reached rung-max ESS
# 36). Real comparables exist (80-93 pool games within a reasonable window of
# this total+spread) -- the default order just reaches them too late.
#
# So: detect whether THIS ask is itself tail on total/absp (a z-score check
# against the pool's own total/absp mean+sd, independent of style) BEFORE
# building the ladder, and if so, skip straight to bandwidth widening + a
# market-weight discount, deferring composition discount to the end instead
# of the start. This does not invent a new relaxation -- rungs 6-7 of the
# default ladder already discount market weight; calibrate_target()'s damped
# fixed-point still re-centres the delivered weighted-mean total/margin on
# the real market number regardless of which rung gets there, so widening
# reaches the SAME endpoint faster for a tail ask, it does not change what
# gets delivered. An ordinary slate's total/absp sit near the pool mean, so
# `is_tail` stays FALSE and the ladder is byte-identical to before -- this
# is additive, not a change to normal-slate behaviour.
nfl_pool_weights_guarded <- function(G, target, market,
                                     floor_ess = NFL_ESS_FLOOR,
                                     hard_ess  = NFL_ESS_HARDFLOOR,
                                     bw = NFL_POOL_BW, dims = NFL_POOL_DIMS,
                                     weights = NFL_POOL_W, verbose = TRUE) {
  w0 <- weights
  set1 <- function(base, nms, factor) {
    for (nm in nms) { i <- match(nm, dims); if (!is.na(i)) base[i] <- w0[i] * factor }
    base
  }
  # carries ride the style tier: the first thing relaxed (absent dims are a no-op)
  style <- c("fO_pr", "fO_pys", "dO_pr", "dO_pys", "fcarries", "dcarries")
  mkt   <- c("total", "absp", "fpass_yds", "dpass_yds", "fcmp", "dcmp", "h1marg", "h1tot")   # h1*: 2H pool only

  # is_tail: is the ASK itself far in the pool's own total/absp distribution,
  # independent of style? z-score against the pool's real mean/sd on each dim
  # present in `dims`; > 1.75 SD (roughly the top/bottom ~8%) trips it.
  mkt_z <- vapply(c("total", "absp"), function(nm) {
    if (!nm %in% dims || is.null(target[[nm]])) return(0)
    v <- G[[nm]]; sg <- stats::sd(v, na.rm = TRUE)
    if (!is.finite(sg) || sg <= 0) return(0)
    abs((target[[nm]] - mean(v, na.rm = TRUE)) / sg)
  }, 0)
  is_tail <- any(mkt_z > 1.75, na.rm = TRUE)

  rungs <- if (!is_tail) list(
    list(lab = "as asked",               w = w0,                                       bw = bw),
    list(lab = "dO weight x0.55",         w = set1(w0, c("dO_pr","dO_pys"), .55),        bw = bw),
    list(lab = "fO+dO weight x0.55",      w = set1(w0, style, .55),                      bw = bw),
    list(lab = "fO+dO weight x0.30",      w = set1(w0, style, .30),                      bw = bw),
    list(lab = "style x0.30, bw x1.3",    w = set1(w0, style, .30),                      bw = bw * 1.3),
    list(lab = "style x0.30, bw x1.7",    w = set1(w0, style, .30),                      bw = bw * 1.7),
    list(lab = "style x0.30, bw x1.7, mkt x0.75",
         w = set1(set1(w0, style, .30), mkt, .75), bw = bw * 1.7),
    list(lab = "style x0.30, bw x1.7, mkt x0.55",
         w = set1(set1(w0, style, .30), mkt, .55), bw = bw * 1.7)
  ) else list(
    # TAIL ORDER -- widen bandwidth and discount market weight FIRST (the
    # dims actually driving the distance), defer composition discount to the
    # last two rungs instead of the first three. Same end-states as the
    # default ladder (bw x1.7, mkt x0.55, style x0.30 all appear, just
    # reordered), so this never reaches a wider relaxation than the default
    # ladder already permitted -- it just gets there in fewer wasted rungs.
    list(lab = "as asked",                          w = w0,                     bw = bw),
    list(lab = "bw x1.3",                           w = w0,                     bw = bw * 1.3),
    list(lab = "bw x1.7",                           w = w0,                     bw = bw * 1.7),
    list(lab = "bw x1.7, mkt x0.75",                w = set1(w0, mkt, .75),     bw = bw * 1.7),
    list(lab = "bw x1.7, mkt x0.55",                w = set1(w0, mkt, .55),     bw = bw * 1.7),
    list(lab = "bw x1.7, mkt x0.55, style x0.55",   w = set1(set1(w0, mkt, .55), style, .55), bw = bw * 1.7),
    list(lab = "bw x1.7, mkt x0.55, style x0.30",   w = set1(set1(w0, mkt, .55), style, .30), bw = bw * 1.7),
    list(lab = "bw x1.7, mkt x0.30, style x0.30",   w = set1(set1(w0, mkt, .30), style, .30), bw = bw * 1.7))
  tried <- list()
  for (i in seq_along(rungs)) {
    rg  <- rungs[[i]]
    cal <- nfl_calibrate_target(G, target, market, bw = rg$bw, weights = rg$w, dims = dims)
    r   <- nfl_pool_weights(G, cal$target, bw = rg$bw, weights = rg$w, dims = dims)
    tried[[i]] <- data.table(rung = i - 1L, move = rg$lab, ess = r$ess,
                             total = cal$total, margin = cal$margin)
    if (r$ess >= floor_ess) {
      if (verbose && i > 1) {
        cat(sprintf("[nfl] ESS guard: relaxed to rung %d (%s) -- ESS %.0f\n",
                    i - 1L, rg$lab, r$ess)); print(rbindlist(tried), digits = 4)
      }
      return(list(w = r$w, ess = r$ess, n = r$n, bw = rg$bw, target = cal$target,
                  total = cal$total, margin = cal$margin,
                  relaxed = i > 1L, rung = i - 1L, ladder = rbindlist(tried)))
    }
  }
  best <- rbindlist(tried)
  if (verbose) { cat("[nfl] ESS guard: ladder exhausted --\n"); print(best, digits = 4) }
  if (max(best$ess) < hard_ess)
    stop(sprintf("REFUSED: NFL pool ESS tops out at %.0f (hard floor %d) for this ask -- ",
                 max(best$ess), hard_ess),
         "no comparable game in the pool. Widen the output by hand or add the ",
         "2019-2020 low-weight tail (BUILD QUEUE part 4).")
  i <- which.max(best$ess); rg <- rungs[[i]]
  cal <- nfl_calibrate_target(G, target, market, bw = rg$bw, weights = rg$w, dims = dims)
  r   <- nfl_pool_weights(G, cal$target, bw = rg$bw, weights = rg$w, dims = dims)
  list(w = r$w, ess = r$ess, n = r$n, bw = rg$bw, target = cal$target,
       total = cal$total, margin = cal$margin, relaxed = TRUE, rung = i - 1L, ladder = best)
}

# =============================================================================
# RB YPC + THE BALANCED MATCHER (candidate B4)  (inlined from GTS/NFL/R/
# build_pool.R -- rb_ypc_team_games, rb_ypc_priors, rb_ypc_slate_prior,
# pool_add_rb_ypc, eb_solve, eb_relax, pool_weights_balanced. Keep in step.)
# -----------------------------------------------------------------------------
# Only runs when options(nfl.pool_matcher = "balanced"). Needs position_map.rds
# in nfl_data_dir() (RB/FB identity for the carries).
# =============================================================================

# team-game RB/FB non-scramble carries, season-centred (s), plus split-half k.
# Cached per data dir + file stamps: a classic card calls this once per game.
.nfl_rb_cache <- new.env()
nfl_rb_ypc_team_games <- function(seasons = nfl_pool_seasons()) {
  dd <- nfl_data_dir()
  pmf <- file.path(dd, "position_map.rds")
  if (!file.exists(pmf))
    stop("balanced matcher: no position_map.rds in ", dd,
         " -- the weekly refresh ships it with the era files")
  fs  <- c(pmf, file.path(dd, sprintf("slim_%d_era.rds", seasons)))
  key <- paste(dd, paste(seasons, collapse = ","), paste(file.mtime(fs), collapse = ","))
  if (identical(.nfl_rb_cache$key, key)) return(.nfl_rb_cache$TG)

  pm <- readRDS(pmf); setDT(pm)
  pm <- pm[, .(season, gsis_id, position)]
  E <- rbindlist(lapply(seasons, function(y) {
    x <- readRDS(file.path(dd, sprintf("slim_%d_era.rds", y))); setDT(x)
    x[kind == 3L & !is.na(posteam) & !is.na(rusher_player_id) &
        (is.na(scramble) | scramble == 0),
      .(season, week, game_id, team = posteam, opp = defteam,
        gsis_id = rusher_player_id, yds)]
  }))
  E <- merge(E, pm, by = c("season", "gsis_id"), all.x = TRUE)[position %in% c("RB", "FB")]
  E[is.na(yds), yds := 0]
  S2 <- E[, var(yds)]
  TG <- E[, .(car = .N, yds = sum(yds)), by = .(season, week, game_id, team, opp)]
  TG[, ypc := yds / car]
  TG[, lg := sum(yds) / sum(car), by = season]
  TG[, s := yds - lg * car]
  TG[, h := week %% 2L]
  # k from complete seasons only (17+ weeks): a season two weeks old splits into
  # one-week halves, and their noise would roughly double the defensive k.
  full <- TG[, .(wk = max(week)), by = season][wk >= 17L, season]
  if (!length(full)) full <- unique(TG$season)
  kfor <- function(side) {
    hh <- TG[season %in% full, .(y = sum(s) / sum(car)), by = c("season", side, "h")]
    wd <- dcast(hh, as.formula(paste("season +", side, "~ h")), value.var = "y")
    r  <- cor(wd[["0"]], wd[["1"]], use = "complete.obs")
    S2 / max(r * var(hh$y), 1e-6)
  }
  setattr(TG, "k", c(off = kfor("team"), def = kfor("opp")))
  .nfl_rb_cache$key <- key; .nfl_rb_cache$TG <- TG
  TG
}

# to-date prior on every row: season-centred RB YPC over the weeks before, plus
# last season at half weight, shrunk toward 0 by k carries; offence + defence.
nfl_rb_ypc_priors <- function(TG, k = attr(TG, "k"), last_wt = 0.5) {
  td <- function(side, kk) {
    g <- TG[, .(season, week, key = get(side), s, n = car)]
    setorder(g, key, season, week)
    g[, `:=`(cs = cumsum(s) - s, cn = cumsum(n) - n), by = .(key, season)]
    prev <- g[, .(ps = sum(s), pn = sum(n)), by = .(key, season)][, season := season + 1L]
    g <- merge(g, prev, by = c("key", "season"), all.x = TRUE)
    g[is.na(ps), `:=`(ps = 0, pn = 0)]
    g[, v := (cs + last_wt * ps) / (cn + last_wt * pn + kk)]
    g[, .(season, week, key, v)]
  }
  o <- td("team", k[["off"]]); setnames(o, c("key", "v"), c("team", "off_pri"))
  d <- td("opp",  k[["def"]]); setnames(d, c("key", "v"), c("opp",  "def_pri"))
  TG <- merge(TG, o, by = c("season", "week", "team"), all.x = TRUE)
  TG <- merge(TG, d, by = c("season", "week", "opp"),  all.x = TRUE)
  TG[, prior := off_pri + def_pri]
  setattr(TG, "k", k)
  TG
}

# the slate's prior: each side appended as a zero-carry team-game after the
# last week on file, so the prior is every played week + last season at half.
nfl_rb_ypc_slate_prior <- function(TG, games, season, last_wt = 0.5) {
  wk <- max(c(0L, TG$week[TG$season == season])) + 1L
  ph <- games[, .(season = as.integer(season), week = wk, game_id = "__slate__",
                  team, opp, car = 0L, yds = 0, ypc = NA_real_, lg = NA_real_,
                  s = 0, h = NA_integer_)]
  X <- nfl_rb_ypc_priors(rbind(TG, ph, fill = TRUE), k = attr(TG, "k"), last_wt = last_wt)
  merge(games, X[game_id == "__slate__", .(team, opp, off_pri, def_pri, prior)],
        by = c("team", "opp"), all.x = TRUE, sort = FALSE)
}

# pool rows' season-centred RB YPC per side, NA below 10 RB carries; plus the
# side's RB/FB rushing yards (_rbyds, the rushing ask's column; no carry floor)
nfl_pool_add_rb_ypc <- function(G, TG) {
  G <- copy(G); tk <- paste(TG$game_id, TG$team)          # row order kept: w aligns
  for (sd_ in c("f", "d")) {
    j   <- match(paste(G$game_id, G[[paste0(sd_, "team")]]), tk)
    car <- TG$car[j]; yc <- TG$ypc[j] - TG$lg[j]
    yc[is.na(car) | car < NFL_RB_YPC_MIN_CAR] <- NA_real_
    set(G, j = paste0(sd_, "_rbcar"), value = car)
    set(G, j = paste0(sd_, "_ypc_c"), value = yc)
    set(G, j = paste0(sd_, "_rbyds"), value = TG$yds[j])
  }
  G
}

# one side's RB rushing target: c(target, coverage). `players` = the sheet's rows
# (team, route_base, carry_usage, player); `lines` = attr(props, "rush"). NA target
# when no RB is lined or the lined RBs carry under NFL_RUSH_MIN_COV of the side's
# RB carry_usage. Names match on a suffix/punctuation-insensitive key.
nfl_name_key <- function(x)
  gsub("[^a-z]", "", sub("[[:space:]]+(jr|sr|ii|iii|iv|v)[.]?$", "", tolower(x)))
nfl_rush_target <- function(tm, players, lines, mm = NFL_RUSH_MM, min_cov = NFL_RUSH_MIN_COV) {
  if (is.null(players) || is.null(lines) || !nrow(lines)) return(c(NA_real_, 0))
  P <- as.data.table(players)[team == tm & route_base == "RB" & carry_usage > 0,
                              .(key = nfl_name_key(player), carry_usage)]
  L <- merge(P, as.data.table(lines)[, .(key = nfl_name_key(player), line)], by = "key")
  if (!nrow(L)) return(c(NA_real_, 0))
  cov <- sum(L$carry_usage) / sum(P$carry_usage)
  c(if (cov >= min_cov) sum(L$line) * mm / cov else NA_real_, cov)
}

# entropy balancing: w closest to q in KL with sum_j w_j G_j = 0 (damped Newton
# on the convex dual).
nfl_eb_solve <- function(q, G, maxit = 60, tol = 1e-6) {
  K <- ncol(G); lam <- numeric(K)
  fd <- function(l) { e <- drop(G %*% l); m <- max(e); log(sum(q * exp(e - m))) + m }
  f0 <- fd(lam)
  for (it in seq_len(maxit)) {
    e <- drop(G %*% lam); p <- q * exp(e - max(e)); p <- p / sum(p)
    g <- drop(crossprod(G, p))
    if (max(abs(g)) < tol) return(list(w = p, ok = TRUE))
    H <- crossprod(G * p, G) - tcrossprod(g)
    st <- tryCatch(solve(H + diag(1e-9, K), g), error = function(e) g)
    s <- 1
    repeat {
      ln <- lam - s * st; f1 <- fd(ln)
      if (is.finite(f1) && f1 <= f0 - 1e-4 * s * sum(g * st)) break
      s <- s / 2
      if (s < 1e-10) return(list(w = p, ok = FALSE))
    }
    lam <- ln; f0 <- f1
  }
  list(w = p, ok = FALSE)
}

# grouped asks, in order; each group's alpha bisected to hold the ESS floor.
nfl_eb_relax <- function(q, groups, sdv, floor_ess) {
  keep <- which(q > 0); q <- q[keep] / sum(q[keep])
  ess  <- function(w) 1 / sum(w^2)
  G <- NULL; w <- q; alpha <- rep(NA_real_, length(groups))
  for (k in seq_along(groups)) {
    cl <- which(is.finite(groups[[k]]$t))
    if (!length(cl)) next
    X  <- groups[[k]]$X[keep, cl, drop = FALSE]; tg <- groups[[k]]$t[cl]
    ok <- is.finite(X); X[!ok] <- 0
    sd_k <- sdv[[k]][cl]
    m0 <- colSums(X * ok * w) / pmax(colSums(ok * w), 1e-300)
    mk <- function(a) {
      ta <- m0 + a * (tg - m0)
      sweep(sweep(X, 2, ta, "-"), 2, sd_k, "/") * ok
    }
    try1 <- function(a) {
      r <- nfl_eb_solve(q, cbind(G, mk(a)))
      r$pass <- r$ok && ess(r$w) >= floor_ess; r
    }
    amax <- if (is.null(groups[[k]]$amax)) 1 else groups[[k]]$amax
    r <- try1(amax)
    if (r$pass) { a <- amax } else {
      lo <- 0; hi <- amax; rl <- NULL
      for (b in 1:10) {
        mid <- (lo + hi) / 2; rm_ <- try1(mid)
        if (rm_$pass) { lo <- mid; rl <- rm_ } else hi <- mid
      }
      a <- lo
      r <- if (is.null(rl)) nfl_eb_solve(q, cbind(G, mk(0))) else rl
      if (!r$ok) r$w <- w
    }
    G <- cbind(G, mk(a)); w <- r$w; alpha[k] <- a
  }
  list(w = w, keep = keep, alpha = alpha)
}

# THE BALANCED MATCHER -- same return shape as nfl_pool_weights_guarded, plus
# market_alpha, ypc_alpha, ypc_ask, ypc_pool, props_*, rush_* and market_miss.
# rush = c(f = , d = ) the RB rushing-yard targets (nfl_rush_target; NA = that
# side asks nothing), asked after YPC and the prop lines; NULL = no rushing ask.
# Base: the 6-dim kernel at the game's own dims, no calibrate_target. Asks:
# market exact, then RB YPC (ypc = c(f=, d=) matchup priors) at ypc_alpha.
# RELAX OR REFUSE: narrowest base width (NFL_EB_BWS) that meets the market
# exactly at ESS >= floor, YPC alpha bisected within it; failing that, the
# widest base with the market only at the HARD floor, flagged; failing that,
# stop(). It never returns a market it did not hit.
nfl_pool_weights_balanced <- function(G, target, market, ypc = NULL, props = NULL,
                                      rush = NULL,
                                      floor_ess = NFL_ESS_FLOOR,
                                      hard_ess  = NFL_ESS_HARDFLOOR,
                                      bws = NFL_EB_BWS, ypc_alpha = NFL_EB_YPC_ALPHA,
                                      props_alpha = 1, rush_alpha = 1,
                                      ask_order = c("ypc", "props", "rush"),
                                      weights = NFL_POOL_W, exclude = NULL,
                                      verbose = TRUE) {
  groups <- list(market = list(X = cbind(G$pts_sum, G$margin),
                               t = c(market$total, market$margin), amax = 1))
  extra <- list()
  if (!is.null(ypc)) {
    if (!all(c("f_ypc_c", "d_ypc_c") %in% names(G)))
      stop("nfl_pool_weights_balanced: G has no f_ypc_c / d_ypc_c (nfl_pool_add_rb_ypc)")
    extra$ypc <- list(X = cbind(G$f_ypc_c, G$d_ypc_c),
                      t = unname(c(ypc[["f"]], ypc[["d"]])), amax = ypc_alpha)
  }
  # the QB prop lines: each side's pass yards and completions, NA = no line
  # (that column drops out). Real market data, asked exactly unless ESS says no.
  if (!is.null(props) && any(is.finite(props))) {
    pc <- c("fpass_yds", "dpass_yds", "fcmp", "dcmp")
    extra$props <- list(X = as.matrix(G[, ..pc]),
                        t = unname(vapply(pc, function(k) props[k] %||% NA_real_, 0)),
                        amax = props_alpha)
  }
  # each side's RB/FB rushing yards from the board's RB lines, NA = no ask
  if (!is.null(rush) && any(is.finite(rush))) {
    if (!all(c("f_rbyds", "d_rbyds") %in% names(G)))
      stop("nfl_pool_weights_balanced: G has no f_rbyds / d_rbyds (nfl_pool_add_rb_ypc)")
    extra$rush <- list(X = cbind(G$f_rbyds, G$d_rbyds),
                       t = unname(c(rush[["f"]], rush[["d"]])), amax = rush_alpha)
  }
  groups <- c(groups, extra[intersect(ask_order, names(extra))])
  sdv <- lapply(groups, function(g) apply(g$X, 2, sd, na.rm = TRUE))
  base <- function(b) {
    q <- nfl_pool_weights(G, target, bw = b, weights = weights)$w
    if (!is.null(exclude)) { q[exclude] <- 0; q <- q / sum(q) }
    q
  }
  full <- function(r) { w <- numeric(nrow(G)); w[r$keep] <- r$w; w }
  alpha_of <- function(al, g) { i <- match(g, names(groups)); if (is.na(i)) NA_real_ else al[i] }
  pack <- function(w, b, al, relaxed, rung, ladder) {
    tot <- nfl_wmean(G$pts_sum, w); mgn <- nfl_wmean(G$margin, w)
    pm <- if (!is.null(extra$props))
      c(fpass_yds = nfl_wmean(G$fpass_yds, w), dpass_yds = nfl_wmean(G$dpass_yds, w),
        fcmp = nfl_wmean(G$fcmp, w), dcmp = nfl_wmean(G$dcmp, w)) else NULL
    list(w = w, ess = nfl_ess(w), n = nrow(G), bw = b, weights = weights,
         target = target, total = tot, margin = mgn,
         relaxed = relaxed, rung = rung, ladder = ladder,
         matcher = "balanced", market_alpha = al[1],
         ypc_alpha = alpha_of(al, "ypc"), props_alpha = alpha_of(al, "props"),
         ypc_ask  = if (!is.null(ypc)) c(f = ypc[["f"]], d = ypc[["d"]]) else NULL,
         ypc_pool = if (!is.null(ypc)) c(f = nfl_wmean(G$f_ypc_c, w), d = nfl_wmean(G$d_ypc_c, w)) else NULL,
         props_ask = if (!is.null(extra$props)) setNames(extra$props$t, names(pm)) else NULL,
         props_pool = pm,
         rush_alpha = alpha_of(al, "rush"),
         rush_ask  = if (!is.null(extra$rush)) c(f = rush[["f"]], d = rush[["d"]]) else NULL,
         rush_pool = if (!is.null(extra$rush)) c(f = nfl_wmean(G$f_rbyds, w), d = nfl_wmean(G$d_rbyds, w)) else NULL,
         market_miss = c(total = tot - market$total, margin = mgn - market$margin))
  }
  tried <- list()
  for (i in seq_along(bws)) {
    r <- nfl_eb_relax(base(bws[i]), groups, sdv, floor_ess)
    w <- full(r)
    tried[[i]] <- data.table(rung = i - 1L, bw = bws[i], ess = nfl_ess(w),
                             market_alpha = r$alpha[1],
                             ypc_alpha = alpha_of(r$alpha, "ypc"),
                             props_alpha = alpha_of(r$alpha, "props"),
                             rush_alpha = alpha_of(r$alpha, "rush"))
    if (isTRUE(r$alpha[1] == 1)) {
      if (verbose && i > 1) cat(sprintf("[nfl] EB matcher: base width %.1f (rung %d) -- ESS %.0f\n",
                                        bws[i], i - 1L, nfl_ess(w)))
      return(pack(w, bws[i], r$alpha, i > 1L, i - 1L, rbindlist(tried)))
    }
  }
  # no width meets the market at the floor: widest base, market only, hard floor
  b <- tail(bws, 1)
  r <- nfl_eb_relax(base(b), groups["market"], sdv["market"], hard_ess)
  w <- full(r)
  al <- c(r$alpha[1], rep(0, length(groups) - 1L))
  ladder <- rbind(rbindlist(tried), data.table(rung = length(bws), bw = b, ess = nfl_ess(w),
                  market_alpha = r$alpha[1], ypc_alpha = alpha_of(al, "ypc"),
                  props_alpha = alpha_of(al, "props"), rush_alpha = alpha_of(al, "rush")))
  if (verbose) { cat("[nfl] EB matcher: floor not reached at any base width --\n"); print(ladder, digits = 4) }
  if (!isTRUE(r$alpha[1] == 1))
    stop(sprintf("REFUSED: NFL pool -- the widest base (%.1f) cannot hit the market at ESS %d. ", b, hard_ess),
         "No comparable game in the pool. Widen the output by hand or add the ",
         "2019-2020 low-weight tail (BUILD QUEUE part 4).")
  if (verbose) cat(sprintf("[nfl] EB matcher: market hit at ESS %.0f (< floor %d, >= hard %d); other asks dropped\n",
                           nfl_ess(w), floor_ess, hard_ess))
  pack(w, b, al, TRUE, length(bws), ladder)
}

# One entry point for run_nfl_simulation: the matcher the flag names.
# kernel: the shipped path, untouched. balanced: B4 on the 6-dim base target
# (the prop pass-yard / completion dims are kernel-only asks and are not used).
# players / rush_lines (the sheet's rows, attr(props, "rush")) feed the RB rushing
# ask when nfl_balanced_rush() is on; the kernel path never reads them.
# TILT MODE (opt-in, 12 Oct 2026, BUF@LAR 54.5-total MNF). An extreme-total ask has almost no close comparables, so the
# kernel ladder ends by discounting the market weight and delivers ~51 points on a 54.5 total. Tilt mode instead takes the
# pool's real comparables (total within 3 of the ask, spread within -2/+2.5 of it) and reweights them smoothly (exponential
# tilt, light ridge) so their average ACTUAL points, margin, both teams' pass yards, completions and carries land on the
# asks together. The pool is thin (ESS ~40) by design; the player-level draws add their own variance. Turned on by the game
# tab's pool_mode = "tilt" (or options(nfl.pool_tilt = TRUE)); anything else runs the kernel ladder exactly as before.
# Returns NULL (-> the kernel path) when fewer than 40 comparables exist.
nfl_pool_tilt <- function(Gp, target, market, min_n = 40L, ridge = 0.03) {
  sub <- Gp[total >= market[["total"]] - 3 & absp >= market[["margin"]] - 2 & absp <= market[["margin"]] + 2.5]
  if (nrow(sub) < min_n) { message("[nfl] tilt mode: only ", nrow(sub), " comparable games -- using the kernel ladder"); return(NULL) }
  tg <- c(pts_sum = market[["total"]], margin = market[["margin"]])
  for (nm in c("fpass_yds", "dpass_yds", "fcmp", "dcmp", "fcarries", "dcarries"))
    if (!is.null(target[[nm]]) && is.finite(target[[nm]]) && nm %in% names(sub) && stats::sd(sub[[nm]], na.rm = TRUE) > 0) tg[nm] <- target[[nm]]
  tcols <- names(tg); sub <- sub[complete.cases(sub[, ..tcols])]
  if (nrow(sub) < min_n) return(NULL)
  X <- sapply(names(tg), function(nm) (sub[[nm]] - tg[[nm]]) / stats::sd(sub[[nm]]))
  lb <- if ("pool_mult" %in% names(sub)) log(sub$pool_mult) else rep(0, nrow(sub))   # low_fg_wt: a base weight
  nb <- log(sum(exp(lb)))
  f  <- function(l) { z <- as.vector(X %*% l) + lb; m <- max(z); m + log(sum(exp(z - m))) - nb + 0.5 * ridge * sum(l^2) }
  gr <- function(l) { z <- as.vector(X %*% l) + lb; w <- exp(z - max(z)); w <- w / sum(w); as.vector(crossprod(X, w)) + ridge * l }
  o <- stats::optim(rep(0, ncol(X)), f, gr, method = "BFGS", control = list(maxit = 500))
  z <- as.vector(X %*% o$par) + lb; w <- exp(z - max(z)); w <- w / sum(w)
  list(Gp = sub, matcher = "kernel", w = w, ess = nfl_ess(w), n = nrow(sub), bw = NA_real_, target = target,
       total = sum(w * sub$pts_sum), margin = sum(w * sub$margin), relaxed = TRUE, rung = 98L, ladder = NULL)
}

nfl_pool_match <- function(Gp, target, market, dims, weights, fav, dog,
                           matcher = nfl_pool_matcher(), players = NULL,
                           rush_lines = NULL, ...) {
  if (identical(matcher, "kernel"))
    return(c(list(Gp = Gp, matcher = "kernel"),
             nfl_pool_weights_guarded(Gp, target, market = market, dims = dims,
                                      weights = weights, verbose = FALSE)))
  if (!identical(matcher, "balanced"))
    stop("nfl.pool_matcher must be \"kernel\" or \"balanced\", not ", matcher)
  TG  <- nfl_rb_ypc_team_games()
  Gb  <- nfl_pool_add_rb_ypc(Gp, TG)
  # sheet codes -> nflverse codes (the sheets say LAR, nflverse says LA; any
  # other miss leaves ypc NULL, i.e. the market-only ask, below)
  nv  <- function(x) ifelse(x == "LAR", "LA", x)
  pri <- nfl_rb_ypc_slate_prior(TG, data.table(team = nv(c(fav, dog)), opp = nv(c(dog, fav))),
                                season = max(TG$season))
  ypc <- c(f = pri$prior[pri$team == nv(fav)], d = pri$prior[pri$team == nv(dog)])
  if (!all(is.finite(ypc))) ypc <- NULL      # an unknown team: market only (B1)
  base <- target[NFL_POOL_DIMS]
  mkt  <- market[c("total", "margin")]
  # the posted QB lines the kernel takes as dims (pass yards, and completions
  # unless nfl.target_cmp is off) become a balancing group here: exact where
  # posted. options(nfl.balanced_props = FALSE) asks market + YPC only (B4).
  props <- NULL
  if (isTRUE(getOption("nfl.balanced_props", TRUE))) {
    pv <- vapply(c("fpass_yds", "dpass_yds", "fcmp", "dcmp"),
                 function(k) market[[k]] %||% NA_real_, 0)
    if (any(is.finite(pv))) props <- pv
  }
  # the RB rushing ask (test 5 part 5), off by default: each side's target from the
  # board's RB lines over the sheet's RB carry_usage, in the sheet's own codes
  rush <- NULL; rush_cov <- NULL
  if (nfl_balanced_rush()) {
    rf <- nfl_rush_target(fav, players, rush_lines)
    rd <- nfl_rush_target(dog, players, rush_lines)
    rush_cov <- c(f = rf[2], d = rd[2])
    if (any(is.finite(c(rf[1], rd[1])))) rush <- c(f = rf[1], d = rd[1])
  }
  c(list(Gp = Gb, rush_cov = rush_cov),
    nfl_pool_weights_balanced(Gb, base, mkt, ypc = ypc, props = props, rush = rush,
                              verbose = FALSE, ...))
}

# =============================================================================
# THE ALLOCATORS  (inlined from GTS/NFL/R/share_curves.R + rz_role.R + dst.R,
# runtime paths only -- the DB builders and split-half harnesses stay in the
# GTS/NFL tree. Numbers here MUST match those files.)
# =============================================================================

# (nP x 5) P(player | catch in band b) from a roster carrying the 5 band cols.
# A band nobody is typed into falls back to `usage` (or a flat split).
nfl_catch_pb <- function(R, band_cols = NFL_BAND_COLS) {
  nR <- nrow(R); if (!nR) return(matrix(0, 0, 5L))
  M <- as.matrix(R[, ..band_cols]); M[!is.finite(M)] <- 0
  fallback <- if ("usage" %in% names(R) && sum(R$usage, na.rm = TRUE) > 0) R$usage else rep(1 / nR, nR)
  cs <- colSums(M)
  for (b in seq_len(5L)) if (cs[b] <= 0) M[, b] <- fallback
  sweep(M, 2, colSums(M), "/")
}

# list(normal, sy, gl) carry-probability vectors. Blank / 0 sy_share|gl_share
# falls back to carry_usage.
nfl_carry_pb <- function(S) {
  cu <- as.numeric(S$carry_usage); cu[!is.finite(cu)] <- 0
  pick <- function(col) {
    v <- if (col %in% names(S)) as.numeric(S[[col]]) else rep(NA_real_, nrow(S))
    v[!is.finite(v) | v == 0] <- NA_real_
    ifelse(is.na(v), cu, v)
  }
  norm1 <- function(p) { s <- sum(p); if (s <= 0) rep(1 / length(p), length(p)) else p / s }
  list(normal = norm1(cu), sy = norm1(pick("sy_share")), gl = norm1(pick("gl_share")))
}

# P(player | the completion was flagged inside-20). Typed rz_tgt_share wins;
# blank = positional multiplier on open-field target share, renormalised.
nfl_rz_pb <- function(R, k_rz = 12) {
  nR <- nrow(R); if (!nR) return(numeric(0))
  pos <- as.character(R$pos); pos[is.na(pos) | !pos %in% names(NFL_RZ_POS_FACTOR)] <- "WR"
  if (all(NFL_BAND_COLS %in% names(R))) {
    M <- as.matrix(R[, ..NFL_BAND_COLS]); M[!is.finite(M)] <- 0; s <- rowSums(M)
  } else if ("usage" %in% names(R)) s <- as.numeric(R$usage) else s <- rep(1, nR)
  s[!is.finite(s) | s < 0] <- 0
  s <- if (sum(s) <= 0) rep(1 / nR, nR) else s / sum(s)
  seed <- s * NFL_RZ_POS_FACTOR[pos]; seed <- seed / sum(seed)
  raw <- seed
  if ("rz_tgt_share" %in% names(R)) {
    tv <- as.numeric(R$rz_tgt_share); ok <- is.finite(tv) & tv > 0
    raw[ok] <- tv[ok]
  }
  raw[!is.finite(raw) | raw < 0] <- 0
  if (sum(raw) <= 0) return(rep(1 / nR, nR))
  raw / sum(raw)
}

# deal a drawn game's completion events to pass-catchers, CATCH BY CATCH, with
# the inside-20 branch spliced in. rz == 0 -> band deal; rz == 1 -> one shared
# per-sim Dirichlet(a0 * pb_rz). Returns per (sim, player): rec, ryds, rtd,
# rec_b5 (31+ readback), rec_rz (inside-20 readback).
nfl_deal_receiving <- function(events, pb, pb_rz, players, a0 = NFL_CATCH_A0, n_sims) {
  nP <- length(players)
  E <- data.table::as.data.table(events)
  empty <- data.table(sim = integer(0), player = character(0), rec = integer(0),
                       ryds = numeric(0), rtd = numeric(0),
                       rec_b5 = integer(0), rec_rz = integer(0))
  if (!nrow(E) || !nP) return(empty)
  E <- E[is.finite(sim)]
  rzc  <- if ("rz" %in% names(E)) E$rz else rep(0L, nrow(E))
  E_of <- E[is.na(rzc) | rzc != 1L]
  E_rz <- E[!is.na(rzc) & rzc == 1L]

  # open field: band by band, one Dirichlet draw per (sim, band)
  of <- empty[0]
  if (nrow(E_of)) {
    E_of <- data.table::copy(E_of)
    E_of[, b := nfl_band_of(yds)][, w := NA_integer_]
    for (bb in seq_len(5L)) {
      ii <- which(E_of$b == bb)
      if (length(ii))
        data.table::set(E_of, ii, "w", nfl_dirichlet_winners(E_of$sim[ii], pb[, bb], a0, n_sims))
    }
    of <- E_of[, .(rec = .N, ryds = sum(yds), rtd = sum(td == 1L, na.rm = TRUE),
                   rec_b5 = sum(b == 5L)), by = .(sim, w)]
    of[, player := players[w]][, w := NULL][, rec_rz := 0L]
  }
  # inside 20: one shared per-sim player vector
  rz <- empty[0]
  if (nrow(E_rz)) {
    E_rz <- data.table::copy(E_rz)
    E_rz[, w := nfl_dirichlet_winners(sim, pb_rz, a0, n_sims)]
    rz <- E_rz[, .(rec = .N, ryds = sum(yds), rtd = sum(td == 1L, na.rm = TRUE),
                   rec_b5 = sum(nfl_band_of(yds) == 5L)), by = .(sim, w)]
    rz[, player := players[w]][, w := NULL][, rec_rz := rec]
  }
  both <- data.table::rbindlist(list(of, rz), use.names = TRUE)
  both[, .(rec = sum(rec), ryds = sum(ryds), rtd = sum(rtd),
           rec_b5 = sum(rec_b5), rec_rz = sum(rec_rz)), by = .(sim, player)]
}

# deal a drawn game's designed runs to runners (QB included), CARRY BY CARRY.
# Three situations read off the EVENT: goal line (gl==1) first, then short
# yardage (sy==1), then normal. Normal carries get the per-game Dirichlet.
# `qb` + an event column `qr` (1 = kneel or scramble): those runs go to `qb`
# whole, yardage and TDs as played, and only the rest are dealt by share. With
# no `qr` column or no `qb`, every run is dealt by share (the pre-tag behaviour).
# Returns per (sim, player): car, cyds, ctd, and the QB-routed part car_qr, cyds_qr.
nfl_deal_rushing <- function(events, shares, players, a0 = NFL_CARRY_A0, n_sims,
                             qb = NA_character_, qb_scr = NA_real_, ypc = NULL) {
  nP <- length(players)
  E <- data.table::as.data.table(events)
  empty <- data.table(sim = integer(0), player = character(0), car = integer(0),
                      cyds = numeric(0), ctd = numeric(0), car_qr = integer(0), cyds_qr = numeric(0))
  if (!nrow(E)) return(empty)
  E <- data.table::copy(E[is.finite(sim)])
  routed <- empty
  if ("qr" %in% names(E) && length(qb) == 1L && !is.na(qb) && nzchar(qb)) {
    Q <- E[!is.na(qr) & qr == 1L]
    # thin the drawn QB's scrambles to the sheet QB's rate (header: SCRAMBLE THINNING)
    if (nrow(Q) && length(qb_scr) == 1L && is.finite(qb_scr) && qb_scr > 0 && "sr" %in% names(Q)) {
      cand <- which(Q$sc %in% 1L & !(Q$td %in% 1L) & is.finite(Q$sr) & Q$sr > 0)
      if (length(cand)) {
        drop <- cand[stats::runif(length(cand)) > pmin(1, qb_scr / Q$sr[cand])]
        if (length(drop)) Q <- Q[-drop]
      }
    }
    if (nrow(Q))
      routed <- Q[, .(car = .N, cyds = sum(yds), ctd = sum(td == 1L, na.rm = TRUE),
                      car_qr = .N, cyds_qr = sum(yds)), by = sim][, player := qb][]
    E <- E[is.na(qr) | qr != 1L]
  }
  if (!nrow(E) || !nP) return(routed[, names(empty), with = FALSE])
  gl <- if ("gl" %in% names(E)) E$gl else 0L
  sy <- if ("sy" %in% names(E)) E$sy else 0L
  E[, sit := data.table::fifelse(!is.na(gl) & gl == 1L, 3L,
             data.table::fifelse(!is.na(sy) & sy == 1L, 2L, 1L))]
  P <- nfl_carry_pb(shares)
  E[, w := NA_integer_]
  for (q in 2:3) {
    ii <- which(E$sit == q)
    if (length(ii))
      data.table::set(E, ii, "w", sample.int(nP, length(ii), replace = TRUE,
                                             prob = if (q == 2L) P$sy else P$gl))
  }
  ii <- which(E$sit == 1L)
  yt <- if (is.null(ypc)) NULL else suppressWarnings(as.numeric(ypc))
  if (length(ii)) {
    if (!is.null(yt) && any(is.finite(yt) & yt > 0)) {
      ref <- mean(E$yds[is.finite(E$yds)])           # the drawn games' level, every dealt run of this side
      data.table::set(E, ii, "w", nfl_tilted_winners(E$sim[ii], E$yds[ii], P$normal, a0, n_sims, yt, ref))
    } else
      data.table::set(E, ii, "w", nfl_dirichlet_winners(E$sim[ii], P$normal, a0, n_sims))
  }
  out <- E[, .(car = .N, cyds = sum(yds), ctd = sum(td == 1L, na.rm = TRUE)), by = .(sim, w)]
  out[, player := players[w]][, w := NULL][, `:=`(car_qr = 0L, cyds_qr = 0)]
  if (!nrow(routed)) return(out[])
  out <- data.table::rbindlist(list(out, routed), use.names = TRUE)
  out[, .(car = sum(car), cyds = sum(cyds), ctd = sum(ctd),
          car_qr = sum(car_qr), cyds_qr = sum(cyds_qr)), by = .(sim, player)]
}

# =============================================================================
# READING THE SHEET  -- one tab per team + a `game` tab, readxl (SimApp parity).
# Mirrors GTS/NFL/R/slate_sheet.R::read_slate_sheet in shape: the player table
# runs from column A up to the kicker / returners / DST identity field/value
# block at column S, `pys_target` melted onto the team table from the game tab.
# =============================================================================
NFL_PLAYER_COLS <- c("player", "route_base", "pass_share",
                     "0-2", "3-7", "8-15", "16-30", "31+", "rz_tgt_share",
                     "carry_usage", "sy_share", "gl_share", "availability")
NFL_TEAM_FIELDS <- c("kicker", "punt_returner", "kick_returner", "dst", "notes")
NFL_NUM_COLS    <- c("pass_share", NFL_BAND_COLS, "rz_tgt_share",
                     "carry_usage", "sy_share", "gl_share")

# ---- engine data carried by the workbook (15 Oct 2026) -----------------------
# GTS/NFL/R/embed_data.R writes veryHidden tabs ed_meta / ed_events / ed_profiles / ed_dst / ed_posmap holding, as plain cells,
# the tables this engine reads from nfl_data/. This function rebuilds them from the cells (NO unserialize of anything inside the
# workbook), writes its OWN rds files to a temp folder keyed by the sheet's data stamp, and returns that folder. NULL when the
# sheet has no such tabs or they fail the row-count check: the caller then uses nfl_data_dir() exactly as before.
nfl_sheet_data_dir <- function(file_path) {
  tryCatch({
    sh <- readxl::excel_sheets(file_path)
    if (!"ed_meta" %in% sh) return(NULL)
    meta <- as.data.table(readxl::read_excel(file_path, sheet = "ed_meta", col_types = "text"))
    stamp <- meta[table == "_stamp", column][1]
    dir <- file.path(tempdir(), paste0("nfl_sheetdata_", gsub("[^A-Za-z0-9]", "", stamp)))
    if (!file.exists(file.path(dir, "DONE"))) {
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      rd <- function(tb) {
        m <- meta[table == tb & column != "__nrow__"]
        ct <- c(character = "text", integer = "numeric", numeric = "numeric", logical = "logical")[m$class]
        ct[is.na(ct)] <- "text"
        x <- as.data.table(readxl::read_excel(file_path, sheet = tb, col_types = unname(ct)))
        stopifnot(nrow(x) == as.integer(meta[table == tb & column == "__nrow__", class]), identical(names(x), m$column))
        for (j in seq_along(m$column)) if (m$class[j] == "integer") set(x, j = j, value = as.integer(x[[j]]))
        x
      }
      EV <- rd("ed_events")
      for (y in sort(unique(EV$season))) saveRDS(EV[season == y], file.path(dir, sprintf("slim_%d_era.rds", y)))
      saveRDS(rd("ed_profiles"), file.path(dir, "nfl_profiles_with_priors.rds"))
      saveRDS(rd("ed_dst"),      file.path(dir, "nfl_dst_box.rds"))
      saveRDS(rd("ed_posmap"),   file.path(dir, "position_map.rds"))
      writeLines(stamp, file.path(dir, "DONE"))
    }
    attr(dir, "stamp") <- stamp
    dir
  }, error = function(e) { warning("sheet engine data not used (", conditionMessage(e), ") -- falling back to nfl_data"); NULL })
}

read_nfl_input <- function(file_path, slate = NULL, game = NULL) {
  sh <- readxl::excel_sheets(file_path)
  gtab <- sh[tolower(sh) == "game"]
  if (!length(gtab)) stop("NFL workbook needs a `game` tab")
  g <- as.data.table(readxl::read_excel(file_path, sheet = gtab[1]))
  for (nm in c("date", "slate_id", "away", "home", "market_source", "notes", "slate_type"))
    if (nm %in% names(g)) g[[nm]] <- as.character(g[[nm]])
  if ("start_order" %in% names(g)) g[, start_order := suppressWarnings(as.integer(start_order))]
  if (!"slate_type" %in% names(g) || is.na(g$slate_type[1]) || !nzchar(g$slate_type[1]))
    g[, slate_type := if (nrow(g) == 1L) "showdown" else "classic"]
  g[, slate_type := tolower(as.character(slate_type))]

  aux <- sh[tolower(sh) %in% c("projections", "etr")]
  tms <- setdiff(sh, c(gtab, aux)); tms <- tms[!startsWith(tms, "_")]   # "_"-prefixed tabs (_Read_Me) are customer notes, never a team

  read_tab <- function(tm) {
    x <- as.data.table(readxl::read_excel(file_path, sheet = tm,
                                          .name_repair = "unique_quiet"))
    fi <- which(names(x) == "field")
    list(x = x, fi = if (length(fi)) fi[1] else NA_integer_)
  }
  tabs <- setNames(lapply(tms, read_tab), tms)

  # player block: everything left of the `field`/`value` team block
  pl <- rbindlist(lapply(tms, function(tm) {
    z <- tabs[[tm]]; x <- z$x
    if (!is.na(z$fi)) x <- x[, seq_len(z$fi - 1L), with = FALSE]
    x <- x[, !startsWith(names(x), "..."), with = FALSE]
    for (nm in setdiff(NFL_PLAYER_COLS, names(x)))
      x[, (nm) := if (nm %in% NFL_NUM_COLS) NA_real_ else NA_character_]
    x <- x[!is.na(player) & nzchar(as.character(player))]
    x[, team := tm][]
  }), fill = TRUE)

  # team block: the field/value pair
  tt <- rbindlist(lapply(tms, function(tm) {
    z <- tabs[[tm]]
    b <- if (is.na(z$fi)) data.table(field = character(), value = character())
         else z$x[, z$fi + 0:1, with = FALSE]
    setnames(b, c("field", "value")); b <- b[!is.na(field)]
    o <- as.list(setNames(as.character(b$value), b$field))
    data.table(team = tm,
               kicker        = o$kicker        %||% NA_character_,
               punt_returner = o$punt_returner %||% NA_character_,
               kick_returner = o$kick_returner %||% NA_character_,
               dst           = o$dst           %||% NA_character_,
               notes         = o$notes         %||% NA_character_)
  }), fill = TRUE)
  tt[is.na(dst) | !nzchar(trimws(dst)), dst := team]

  prj <- NULL
  hit <- sh[tolower(sh) == "projections"]
  if (length(hit)) {
    prj <- as.data.table(readxl::read_excel(file_path, sheet = hit[1]))
    setnames(prj, tolower(names(prj)))
    if (!"player" %in% names(prj) && "name" %in% names(prj)) setnames(prj, "name", "player")
  }

  # ---- MULTI-SLATE SELECTION -- mirrors cfb_engine.R's read_cfb_input -------
  # `in_classics` on the game tab: a `;`-separated list of contest tags each
  # game row belongs to (e.g. "classic_main;classic_2"). `showdown_slice`:
  # one game tagged as a standalone showdown subset of a classic card. Either
  # column absent -- this is a legacy single-slate sheet, behaviour unchanged.
  multi <- ("in_classics" %in% names(g)) ||
           (!is.null(prj) && "slate" %in% names(prj))
  if (multi) {
    if (is.null(slate)) {
      slate <- "classic_main"
      message("[nfl] multi-slate workbook, no slate given -- defaulting to classic_main")
    }
    if (identical(tolower(slate), "sd")) {
      if (is.null(game) || !nzchar(game))
        stop("slate = \"SD\" needs game = <showdown_slice label>, e.g. \"SEA_NE\"")
      sel <- g[!is.na(showdown_slice) &
               toupper(trimws(as.character(showdown_slice))) == toupper(trimws(game))]
      if (!nrow(sel)) stop("no game has showdown_slice == \"", game, "\" on this sheet")
      g <- sel
      prj_slate <- "SD"
    } else {
      tok <- strsplit(ifelse(is.na(g$in_classics), "", as.character(g$in_classics)),
                      "\\s*;\\s*")
      inrow <- vapply(tok, function(v) slate %in% v, logical(1))
      if (!any(inrow))
        stop("no game is in classic slate \"", slate, "\" -- check the game tab's in_classics")
      g <- g[inrow]
      # DK/FD classic both require >=2 games (drop_invalid_classic enforces it
      # downstream in app.R) -- a single-game subset crashes the optimiser's
      # scoring step with an opaque "subscript out of bounds" once every
      # lineup gets dropped as invalid. Fail here instead, at read time, with
      # an actionable message: a single game belongs in `showdown_slice`
      # (routes to the NFL/showdown optimiser), not a 1-game `in_classics` tag.
      if (nrow(g) < 2L)
        stop("classic slate \"", slate, "\" has only 1 game -- DK/FD classic needs ",
             ">=2 games. Tag a single-game subset with showdown_slice instead ",
             "of in_classics.")
      prj_slate <- slate
    }
    # kickoff order re-ranks WITHIN the chosen subset (the sheet column is the
    # full-card rank); the classic optimiser's FLEX late-swap pick keys off it.
    if ("start_order" %in% names(g))
      g[, start_order := frank(as.numeric(start_order), ties.method = "first")]
    sel_teams <- unique(c(as.character(g$away), as.character(g$home)))
    pl <- pl[team %in% sel_teams]
    tt <- tt[team %in% sel_teams]
    if (!is.null(prj) && "slate" %in% names(prj))
      # DST identity lives on the team block (tt$dst), not as a player row in
      # pl -- filtering to player %in% pl$player alone drops every DST's
      # projections row, so no DST gets a DKID and classic can never fill the
      # DST slot.
      prj <- prj[as.character(slate) == prj_slate & player %in% c(pl$player, tt$dst)]
  }

  # melt pys_target + derive the DST opponent from the (now possibly sliced) game tab
  tt[, `:=`(pys_target = NA_real_, dst_opp = NA_character_, scr_rate = NA_real_, car_target = NA_real_)]
  for (i in seq_len(nrow(tt))) {
    tm <- tt$team[i]; row <- g[away == tm | home == tm][1]
    if (nrow(row)) {
      tt$pys_target[i] <- if (identical(row$away, tm)) suppressWarnings(as.numeric(row$pys_target_away))
                          else                          suppressWarnings(as.numeric(row$pys_target_home))
      side <- if (identical(row$away, tm)) "scr_rate_away" else "scr_rate_home"
      if (side %in% names(row)) tt$scr_rate[i] <- suppressWarnings(as.numeric(row[[side]]))
      cside <- if (identical(row$away, tm)) "car_target_away" else "car_target_home"
      if (cside %in% names(row)) tt$car_target[i] <- suppressWarnings(as.numeric(row[[cside]]))
      tt$dst_opp[i]    <- if (identical(row$away, tm)) row$home else row$away
    }
  }

  # numeric coercion + blank-share defaults (blank sy/gl -> carry_usage)
  setDT(pl)
  for (cl in NFL_NUM_COLS) if (cl %in% names(pl)) set(pl, j = cl, value = suppressWarnings(as.numeric(pl[[cl]])))
  for (cl in NFL_BAND_COLS) pl[is.na(get(cl)), (cl) := 0]
  pl[is.na(pass_share),  pass_share  := 0]
  pl[is.na(carry_usage), carry_usage := 0]
  pl[is.na(route_base) | route_base == "", route_base := "WR"]
  pl[, availability := tolower(trimws(ifelse(is.na(availability), "", availability)))]
  pl[is.na(sy_share) | sy_share == 0, sy_share := carry_usage]
  pl[is.na(gl_share) | gl_share == 0, gl_share := carry_usage]
  # a man flagged `out` holds no share (the sheet validator guarantees this;
  # belt-and-braces here so a hand-edited sheet can't smuggle one in).
  if (any(pl$availability == "out")) {
    for (cl in c("pass_share", "carry_usage", "sy_share", "gl_share", NFL_BAND_COLS,
                 "rz_tgt_share"))
      pl[availability == "out", (cl) := 0]
  }

  list(game = g, team = tt, players = pl, projections = prj, engine_data_dir = nfl_sheet_data_dir(file_path))
}

# One row per contest on a multi-slate workbook, for a slate-picker UI. A
# legacy single-slate sheet (no `in_classics` on the game tab) has nothing to
# pick -- returns NULL, and the caller shows no picker. Mirrors
# cfb_slate_menu() exactly (same `in_classics` / `showdown_slice` convention,
# same column names) so a workbook builder written for one sport works for
# the other with no per-sport branching.
#   key       stable id for the UI (a select input's value)
#   label     what the picker shows
#   sport     NFL_CLASSIC (classic contests) or NFL (showdowns)
#   slate_arg / game_arg -- pass straight through to read_nfl_input()
nfl_slate_menu <- function(file_path) {
  sh <- readxl::excel_sheets(file_path)
  gtab <- sh[tolower(sh) == "game"]
  if (!length(gtab)) return(NULL)
  g <- as.data.table(readxl::read_excel(file_path, sheet = gtab[1]))
  if (!"in_classics" %in% names(g)) return(NULL)

  tok <- strsplit(ifelse(is.na(g$in_classics), "", as.character(g$in_classics)), "\\s*;\\s*")
  classics <- setdiff(unique(unlist(tok)), "")
  classics <- c(intersect("classic_main", classics), setdiff(classics, "classic_main"))

  classic_rows <- rbindlist(lapply(classics, function(cl) {
    inrow <- vapply(tok, function(v) cl %in% v, logical(1))
    gg <- g[inrow]
    n  <- nrow(gg)
    label <- if (identical(cl, "classic_main")) {
      sprintf("Main - %d game", n)
    } else {
      matchups <- paste(sprintf("%s@%s", gg$away, gg$home), collapse = " + ")
      sprintf("%d-game - %s", n, matchups)
    }
    data.table(menu_key = cl, label = label, sport = "NFL_CLASSIC",
               slate_arg = cl, game_arg = NA_character_)
  }))

  sd_rows <- if ("showdown_slice" %in% names(g)) {
    slices <- unique(g[!is.na(showdown_slice) & showdown_slice != "", showdown_slice])
    rbindlist(lapply(slices, function(sl) {
      gg <- g[showdown_slice == sl][1]
      data.table(menu_key = paste0("SD_", sl),
                 label = sprintf("Showdown - %s @ %s", gg$away, gg$home),
                 sport = "NFL", slate_arg = "SD", game_arg = sl)
    }))
  } else NULL

  out <- rbind(classic_rows, sd_rows, fill = TRUE)
  setnames(out, "menu_key", "key")
  out
}

# The Player/Team/Pos/DKID/.../FDOwn/MVPOwn table the app contract expects,
# built from a player pool (`PL`) + team block (`TT`, for the DST identity)
# plus a contest's `projections` rows, restricted to `valid_players` (the
# players a simulation actually has draws for). Split out of
# run_nfl_simulation so nfl_reslice_for_lineups() can rebuild pricing for a
# different contest WITHOUT re-simulating. Mirrors cfb_build_meta() exactly.
nfl_build_meta <- function(PL, TT, prj, valid_players) {
  # `pos` is computed inside run_nfl_simulation from route_base; a fresh
  # read_nfl_input() (the reslice path) never runs that step, so derive it
  # here too if it is missing -- same rule, so both callers agree.
  if (!"pos" %in% names(PL))
    PL <- copy(PL)[, pos := fifelse(route_base %in% c("WR", "TE", "RB", "QB", "K", "DST"),
                                    route_base, "WR")]
  posmap <- unique(PL[, .(player, Pos = pos)])
  posmap <- rbind(posmap, TT[, .(player = dst, Pos = "DST")], fill = TRUE)
  posmap <- unique(posmap, by = "player")
  meta <- unique(rbind(PL[, .(Player = player, Team = team)],
                       TT[, .(Player = dst, Team = team)], fill = TRUE), by = "Player")
  meta <- merge(meta, posmap, by.x = "Player", by.y = "player", all.x = TRUE)
  meta[is.na(Pos), Pos := "WR"]
  meta <- meta[Player %in% valid_players]
  meta[, `:=`(DKID = NA_character_, DKCID = NA_character_,
              DKSalary = NA_integer_, DKCSalary = NA_integer_,
              FDID = NA_character_, FDSalary = NA_integer_,
              DKProj = NA_real_, DKOwn = 0, CPTOwn = 0,
              FDProj = NA_real_, FDOwn = 0, MVPOwn = 0)]
  if (!is.null(prj) && nrow(as.data.table(prj))) {
    prj <- as.data.table(prj)
    if ("dkproj" %in% names(prj)) meta[prj, DKProj := as.numeric(i.dkproj), on = .(Player = player)]
    if ("dkown"  %in% names(prj)) meta[prj, DKOwn  := as.numeric(i.dkown),  on = .(Player = player)]
    if ("fdproj" %in% names(prj)) meta[prj, FDProj := as.numeric(i.fdproj), on = .(Player = player)]
    if ("fdown"  %in% names(prj)) meta[prj, FDOwn  := as.numeric(i.fdown),  on = .(Player = player)]
    if ("cptown" %in% names(prj)) meta[prj, CPTOwn := as.numeric(i.cptown), on = .(Player = player)]
    if ("mvpown" %in% names(prj)) meta[prj, MVPOwn := as.numeric(i.mvpown), on = .(Player = player)]

    # First non-NA alias wins, never a later blank one. A long multi-slate
    # projections tab carries columns for BOTH shapes on the same wide row
    # (dkid/dksalary for a classic row, dk_id_util/salary_util for a
    # showdown row) -- looping the aliases and overwriting unconditionally
    # meant whichever alias was checked LAST clobbered a real id with NA
    # whenever that alias was blank for this row. FDID also stays character
    # end to end: real FanDuel ids look like "133104-129368", and casting to
    # integer silently turned every one of them into NA.
    coalesce_chr <- function(cols) {
      cols <- intersect(cols, names(prj))
      if (!length(cols)) return(NULL)
      v <- trimws(as.character(prj[[cols[1]]])); v[!nzchar(v)] <- NA_character_
      for (extra in cols[-1]) {
        w <- trimws(as.character(prj[[extra]])); w[!nzchar(w)] <- NA_character_
        v <- fifelse(is.na(v), w, v)
      }
      v
    }
    assign_meta <- function(target, values, as_fun = identity) {
      if (is.null(values)) return(invisible())
      jd <- unique(data.table(player = prj$player, .v = as_fun(values))[!is.na(.v)], by = "player")
      if (nrow(jd)) meta[jd, (target) := i..v, on = .(Player = player)]
    }
    to_int <- function(x) suppressWarnings(as.integer(x))

    assign_meta("DKID",      coalesce_chr(c("dkid", "dk_id", "dk_id_util")))
    assign_meta("DKCID",     coalesce_chr(c("dkcid", "dk_id_cpt")))
    assign_meta("FDID",      coalesce_chr(c("fdid", "fd_id", "fd_id_util")))
    assign_meta("DKSalary",  coalesce_chr(c("salary", "dksalary", "dk_salary", "salary_util")), to_int)
    assign_meta("DKCSalary", coalesce_chr(c("dkcsalary", "salary_cpt")), to_int)
    assign_meta("FDSalary",  coalesce_chr(c("fdsalary", "fd_salary", "fd_salary_util")), to_int)
  }
  meta[is.na(DKOwn), DKOwn := 0][is.na(CPTOwn), CPTOwn := 0]
  meta[is.na(FDOwn), FDOwn := 0][is.na(MVPOwn), MVPOwn := 0]
  meta[]
}

# Re-slice an already-simulated multi-slate CARD down to one contest, WITHOUT
# re-running the dealer. `sim_results`/`sim_metadata` are the classic_main
# outputs -- every game on the card, drawn once. `menu_row` is one row from
# nfl_slate_menu(). The workbook re-read here is cheap (no simulation): it
# exists only to get that contest's own player set and pricing off the
# `projections` tab. StartOrder/GameKey/Pos need no adjustment -- the classic
# optimiser sorts them WITHIN each sim, so filtering to a subset of games
# leaves them correct as-is. Mirrors cfb_reslice_for_lineups() exactly.
nfl_reslice_for_lineups <- function(sim_results, sim_metadata, file_path, menu_row) {
  sl <- read_nfl_input(file_path, slate = menu_row$slate_arg,
                       game = if (is.na(menu_row$game_arg)) NULL else menu_row$game_arg)
  teams <- unique(sl$players$team)
  sr <- as.data.table(sim_results)[Team %in% teams]
  md <- as.data.table(sim_metadata)[Team %in% teams]

  # Cap the sim count on a showdown slice.
  #
  # The NFL showdown config already says default_n_sims = 25,000 -- "plenty to
  # rank the pool" -- but that default never fires in practice, because nobody
  # loads a showdown sheet directly. The classic slate is simulated first and
  # the showdown is resliced out of it, so it silently inherits the classic's
  # count. At 50,000 that costs twice over: the winning-script enumeration is
  # linear in sims, and Phase 2's lineup x sim matrix doubles to ~4 GB, which
  # pushes score_all_lineups onto its memory-efficient path (exact, ~2.2x
  # slower) on a 7.6 GB machine. Halving sims is the single biggest lever on
  # showdown runtime and the config already says it is enough.
  #
  # Sims are iid, so keeping the first N distinct SimIDs is unbiased and
  # deterministic. The classic pool is untouched -- this is the slice only.
  if (identical(as.character(menu_row$slate_arg), "SD")) {
    sd_cap <- tryCatch(get_sport_config("NFL")$default_n_sims, error = function(e) 25000L)
    sd_cap <- if (is.null(sd_cap) || is.na(sd_cap)) 25000L else as.integer(sd_cap)
    ids    <- sort(unique(sr$SimID))
    if (length(ids) > sd_cap) {
      sr <- sr[SimID %in% ids[seq_len(sd_cap)]]
      message(sprintf("[nfl] showdown slice: %s sims kept of %s (config default_n_sims)",
                      format(sd_cap, big.mark = ","), format(length(ids), big.mark = ",")))
    }
  }

  fresh <- nfl_build_meta(sl$players, sl$team, sl$projections, unique(sr$Player))
  pcols <- intersect(c("Pos","DKID","DKCID","DKSalary","DKCSalary","DKProj","DKOwn","CPTOwn",
                       "FDID","FDSalary","FDProj","FDOwn","MVPOwn"), names(md))
  md[, (pcols) := NULL]
  md <- merge(md, fresh, by = c("Player","Team"), all.x = TRUE)

  list(sim_results = sr, metadata = md)
}

# =============================================================================
# SCORING  -- platform-neutral stat lines in, DK / FD fantasy points out.
# `A` carries, per (SimID, player): rec ryds rtd  car cyds ctd  pyds ptd pint
# fgp xp rettd fum  and, for the DST row, def_sacks def_int def_fum_rec def_td
# def_block def_safety pa (is_dst == TRUE). Returns a numeric vector.
# =============================================================================
nfl_score_lines <- function(A, platform = c("DK", "FD"), half = FALSE) {
  platform <- match.arg(platform)
  s  <- NFL_SCORE[[platform]]
  is_dst <- if ("is_dst" %in% names(A)) A$is_dst %in% TRUE else rep(FALSE, nrow(A))
  off <- with(A,
    rec * s$rec + ryds * s$rec_yd + rtd * s$rec_td +
    cyds * s$rush_yd + ctd * s$rush_td +
    pyds * s$pass_yd + ptd * s$pass_td + pint * s$interception +
    data.table::fifelse(ryds >= (if (half) 50 else 100), s$rec_100, 0) +
    data.table::fifelse(cyds >= (if (half) 50 else 100), s$rush_100, 0) +
    data.table::fifelse(pyds >= (if (half) 150 else 300), s$pass_300, 0) +
    fgp + xp * s$xp + rettd * s$return_td + fum * s$fumble_lost)
  dst <- nfl_dst_score(A, half)
  data.table::fifelse(is_dst, dst, off)
}

# =============================================================================
# THE TWO-TEAM CORE  -- used directly for a showdown slate, and looped by
# run_nfl_classic_simulation for a full slate.
# =============================================================================
run_nfl_simulation <- function(input_data, n_sims = 10000, config = NULL,
                               progress_callback = NULL, keep_components = FALSE,
                               seed = NULL, .slate_type = NULL, .props = NULL) {
  say <- function(msg, frac = NULL) {
    if (is.function(progress_callback)) try(progress_callback(msg, frac), silent = TRUE)
    message("[nfl] ", msg)
  }
  if (is.null(n_sims) || is.na(n_sims)) n_sims <- 10000
  n_sims <- as.integer(n_sims)
  # the pool data carried in the sheet (if any) wins over nfl_data/ for this run only
  if (!is.null(input_data$engine_data_dir) && dir.exists(input_data$engine_data_dir)) {
    .nfl_opt <- options(nfl.data_dir = input_data$engine_data_dir, nfl.db_dir = input_data$engine_data_dir)
    on.exit(options(.nfl_opt), add = TRUE)
    say(paste0("engine data: from the sheet (", attr(input_data$engine_data_dir, "stamp"), ")"))
  }

  G  <- as.data.table(input_data$game)
  TT <- as.data.table(input_data$team)
  PL <- copy(as.data.table(input_data$players))
  slate_type <- .slate_type %||% (if ("slate_type" %in% names(G)) tolower(G$slate_type[1]) else "showdown")

  setDT(PL)
  for (cl in NFL_NUM_COLS) if (cl %in% names(PL)) set(PL, j = cl, value = nfl_num(PL[[cl]]))
  if (!"route_base" %in% names(PL)) PL[, route_base := "WR"]
  PL[is.na(route_base) | route_base == "", route_base := "WR"]
  PL[, pos := fifelse(route_base %in% c("WR", "TE", "RB", "QB", "K", "DST"), route_base, "WR")]
  PL[sy_share == 0, sy_share := carry_usage]
  PL[gl_share == 0, gl_share := carry_usage]
  # `usage` -- DERIVED from the bands (the row's band shares weighted by the
  # league mix). Downstream keys off it; it cancels inside the deal.
  M_ <- as.matrix(PL[, ..NFL_BAND_COLS]); M_[!is.finite(M_)] <- 0
  PL[, usage := as.vector(M_ %*% NFL_LEAGUE_BAND_MIX)]

  # ---- which slate team is the favourite -----------------------------------
  # spread is HOME-RELATIVE, signed, + = home favoured (nflfastR / the NFL
  # sheet convention -- the OPPOSITE of CFB).
  away <- as.character(G$away[1]); home <- as.character(G$home[1])
  spread <- suppressWarnings(as.numeric(G$spread[1]))
  fav <- if (is.finite(spread) && spread < 0) away else home
  dog <- setdiff(c(away, home), fav)
  pys <- setNames(suppressWarnings(as.numeric(TT$pys_target)), TT$team)

  say("loading pool", 0.03)
  Gp <- nfl_pool_frame()
  low_fg_wt <- if ("low_fg_wt" %in% names(G)) suppressWarnings(as.numeric(G$low_fg_wt[1])) else NA_real_
  if (is.finite(low_fg_wt) && low_fg_wt > 1) {
    Gp <- nfl_pool_add_low_fg(Gp, low_fg_wt)
    say(sprintf("low field-goal games weighted x%s (%d of %d pool games)", format(min(low_fg_wt, NFL_LOW_FG_WT_CAP)),
                sum(Gp$pool_mult > 1), nrow(Gp)), 0.035)
  }
  med_pr <- stats::median(c(Gp$fO_pr, Gp$dO_pr), na.rm = TRUE)
  pys_f <- if (is.finite(pys[[fav]] %||% NA)) pys[[fav]] else stats::median(Gp$fO_pys)
  pys_d <- if (is.finite(pys[[dog]] %||% NA)) pys[[dog]] else stats::median(Gp$dO_pys)
  total  <- suppressWarnings(as.numeric(G$total[1]))
  target <- list(total = total, absp = abs(spread),
                 fO_pr = med_pr, fO_pys = pys_f,
                 dO_pr = med_pr, dO_pys = pys_d)
  market <- list(total = total, margin = abs(spread))

  # Real pass-yard LEVEL delivery (see nfl_calibrate_target) -- fetch once per
  # sim call unless the caller (run_nfl_classic_simulation, one fetch for the
  # whole card) already supplied .props. Per side independently: a QB with no
  # posted line yet (backup, bye-adjacent, book hasn't hung it) just falls
  # back to the pool median on that side, same as pys does above -- never
  # blocks the OTHER side's real delivery and never blocks the sim.
  # A classic-mode caller (run_nfl_classic_simulation) always supplies .props
  # -- possibly NULL, if the one whole-card fetch failed -- and that NULL is
  # authoritative: retrying per-game would mean up to 12 redundant round-trips
  # to a board that's already down. Only fetch here for a standalone
  # (showdown) call, where .slate_type is unset and nobody fetched yet.
  # QB LINES COME FROM THE SHEET ONLY (Andrew, 5 Oct 2026). The engine used to fetch Pinnacle live and match the
  # lines to the sheet's QB by name, so a sheet's result depended on when it was run: after kickoff the lines are
  # gone, and days later the QB's NEXT game's line could be picked up. The game tab carries what the build pulled:
  # pyds_line_away / _home, cmp_line_away / _home, props_source. A sheet without them runs with no QB anchor.
  # `.props` (a caller's saved board) now only feeds the RB rushing lines of the opt-in balanced matcher.
  sheet_line <- function(stem, tm) {
    cl <- paste0(stem, if (identical(tm, away)) "_away" else "_home")
    if (cl %in% names(G)) suppressWarnings(as.numeric(G[[cl]][1])) else NA_real_
  }
  props <- .props
  pyds_f <- sheet_line("pyds_line", fav); pyds_d <- sheet_line("pyds_line", dog)
  say(if (any(is.finite(c(pyds_f, pyds_d, sheet_line("cmp_line", fav), sheet_line("cmp_line", dog)))))
        sprintf("QB lines: from the sheet (%s)",
                if ("props_source" %in% names(G) && !is.na(G$props_source[1])) G$props_source[1] else "no source noted")
      else "QB lines: none on sheet -- pass-yard / completions anchor off", 0.04)
  dims <- NFL_POOL_DIMS; weights <- NFL_POOL_W
  if (is.finite(pyds_f) || is.finite(pyds_d)) {
    dims <- NFL_POOL_DIMS_PYDS; weights <- NFL_POOL_W_PYDS
    target$fpass_yds <- if (is.finite(pyds_f)) pyds_f else stats::median(Gp$fpass_yds)
    target$dpass_yds <- if (is.finite(pyds_d)) pyds_d else stats::median(Gp$dpass_yds)
    if (is.finite(pyds_f)) market$fpass_yds <- pyds_f
    if (is.finite(pyds_d)) market$dpass_yds <- pyds_d
  }
  # Team completions (NFL_POOL_DIMS_CMP) -- same per-side rules as pass yards.
  cmp_f <- cmp_d <- NA_real_
  if (isTRUE(getOption("nfl.target_cmp", TRUE))) {
    cmp_f <- sheet_line("cmp_line", fav)
    cmp_d <- sheet_line("cmp_line", dog)
    if (is.finite(cmp_f) || is.finite(cmp_d)) {
      dims <- c(dims, NFL_POOL_DIMS_CMP); weights <- c(weights, NFL_POOL_W_CMP)
      target$fcmp <- if (is.finite(cmp_f)) cmp_f else stats::median(Gp$fcmp)
      target$dcmp <- if (is.finite(cmp_d)) cmp_d else stats::median(Gp$dcmp)
      if (is.finite(cmp_f)) market$fcmp <- cmp_f
      if (is.finite(cmp_d)) market$dcmp <- cmp_d
    }
  }

  # SECOND HALF: the data dir is a 2H pool and the game tab carries the halftime state and the 2H line. The pool is
  # matched on the halftime margin and first-half points as well, and delivers the 2H total and (signed) margin.
  if ("h1_margin_home" %in% names(G) && "h1marg" %in% names(Gp)) {
    sgn <- if (identical(fav, home)) 1 else -1
    target$h1marg <- sgn * as.numeric(G$h1_margin_home[1]); target$h1tot <- as.numeric(G$h1_total[1])
    market <- list(total = as.numeric(G$h2_total[1]), margin = sgn * as.numeric(G$h2_margin_home[1]))
    dims <- c(dims, "h1marg", "h1tot"); weights <- c(weights, NFL_POOL_W_H1)
  }

  # Team carries (NFL_POOL_W_CAR) -- opt-in per side from the sheet's game tab.
  car_t <- if ("car_target" %in% names(TT)) setNames(suppressWarnings(as.numeric(TT$car_target)), TT$team) else NULL
  car_f <- if (!is.null(car_t) && fav %in% names(car_t)) car_t[[fav]] else NA_real_
  car_d <- if (!is.null(car_t) && dog %in% names(car_t)) car_t[[dog]] else NA_real_
  if (is.finite(car_f)) { dims <- c(dims, "fcarries"); weights <- c(weights, NFL_POOL_W_CAR)
    target$fcarries <- car_f; market$fcarries <- car_f }
  if (is.finite(car_d)) { dims <- c(dims, "dcarries"); weights <- c(weights, NFL_POOL_W_CAR)
    target$dcarries <- car_d; market$dcarries <- car_d }

  tilt_on <- isTRUE(getOption("nfl.pool_tilt", FALSE)) ||
    ("pool_mode" %in% names(G) && identical(tolower(trimws(as.character(G$pool_mode[1]))), "tilt"))
  r <- if (tilt_on) nfl_pool_tilt(Gp, target, market) else NULL
  if (is.null(r))
  r <- tryCatch(nfl_pool_match(Gp, target, market, dims, weights, fav, dog,
                               players = PL, rush_lines = attr(props, "rush")),
    error = function(e) {
      # 2H only: a halftime state with too few comparables falls back to matching on the 2H line alone
      if (!"h1marg" %in% dims) stop(e)
      say("2H pool: halftime state too rare, matching on the second-half line only", 0.06)
      keep <- !dims %in% c("h1marg", "h1tot")
      nfl_pool_match(Gp, target, market, dims[keep], weights[keep], fav, dog, players = PL, rush_lines = attr(props, "rush"))
    })
  Gp <- r$Gp                                    # the balanced path adds RB YPC columns
  if (identical(r$matcher, "balanced"))
    say(sprintf("pool matcher: balanced (B4) -- base width %.1f, market miss %+.2f / %+.2f, RB YPC alpha %s, prop lines alpha %s",
                r$bw, r$market_miss[["total"]], r$market_miss[["margin"]],
                if (is.finite(r$ypc_alpha)) sprintf("%.2f", r$ypc_alpha) else "n/a (no prior)",
                if (is.finite(r$props_alpha)) sprintf("%.2f", r$props_alpha) else "n/a (no lines)"), 0.07)
  if (identical(r$matcher, "balanced") && !is.null(r$rush_cov))
    say(if (is.finite(r$rush_alpha))
          sprintf("RB rushing ask: alpha %.2f -- ask f %s d %s, pool f %.1f d %.1f",
                  r$rush_alpha, format(round(r$rush_ask[["f"]], 1)), format(round(r$rush_ask[["d"]], 1)),
                  r$rush_pool[["f"]], r$rush_pool[["d"]])
        else sprintf("RB rushing ask: none (lined RB coverage f %.2f d %.2f < %.2f)",
                     r$rush_cov[["f"]], r$rush_cov[["d"]], NFL_RUSH_MIN_COV), 0.07)
  say(sprintf("pool calibrated: ESS %.0f%s, total %.1f, margin %.1f, pys f %.2f d %.2f%s",
              r$ess, if (r$relaxed) sprintf(" [relaxed to rung %d]", r$rung) else "",
              r$total, r$margin, pys_f, pys_d,
              paste0(if ((r$matcher == "kernel" || is.finite(r$props_alpha %||% NA)) && (is.finite(pyds_f) || is.finite(pyds_d)))
                sprintf(", pyds f %s d %s", format(round(pyds_f,1)), format(round(pyds_d,1)))
              else "",
              if ((r$matcher == "kernel" || is.finite(r$props_alpha %||% NA)) && (is.finite(cmp_f) || is.finite(cmp_d)))
                sprintf(", cmp f %s d %s", format(round(cmp_f,1)), format(round(cmp_d,1)))
              else "")), 0.08)
  if (is.finite(car_f) || is.finite(car_d))
    say(sprintf("team carries: ask f %s d %s -> pool f %.1f d %.1f%s",
                format(round(car_f, 1)), format(round(car_d, 1)),
                nfl_wmean(Gp$fcarries, r$w), nfl_wmean(Gp$dcarries, r$w),
                if (identical(r$matcher, "balanced")) " (balanced matcher: ask not applied)" else ""), 0.08)

  set.seed(if (is.null(seed) || is.na(seed))
             as.integer(Sys.time()) %% .Machine$integer.max else as.integer(seed))
  idx  <- sample.int(nrow(Gp), n_sims, TRUE, prob = r$w)
  draw <- Gp[idx]

  say("loading events", 0.12)
  # qr = the QB-routed run tag (kneel | scramble); NA on era files built before
  # the tags existed, and routing is on only when EVERY season carries them.
  EV <- rbindlist(lapply(nfl_pool_seasons(), function(y) {
    x <- readRDS(file.path(nfl_data_dir(), sprintf("slim_%d_era.rds", y))); setDT(x)
    tagged <- all(c("kneel", "scramble") %in% names(x))
    x[, .(game_id, posteam, kind, yds, made, ytg, td, rz, gl, sy,
          qr = if (tagged) as.integer(kneel == 1L | scramble == 1L) else NA_integer_,
          sc = if (tagged) as.integer(scramble) else NA_integer_,
          sr = if ("scr_rate" %in% names(x)) as.numeric(scr_rate) else NA_real_)]
  }))
  qb_routing <- !anyNA(EV[kind == NFL_EVT_RUN, qr])
  say(if (qb_routing) "run events tagged: kneels + scrambles -> the QB" else "run events untagged: every run dealt by share", 0.13)
  setkey(EV, game_id, posteam)
  BLK <- EV[, .(s = .I[1], e = .I[.N]), by = .(game_id, posteam)]; setkey(BLK, game_id, posteam)

  DSTB <- readRDS(file.path(nfl_db_dir(), "nfl_dst_box.rds")); setDT(DSTB)
  setkey(DSTB, game_id, def_team)
  # st_td = the special-teams part of def_td (punt / kickoff / FG-block returns), the
  # only return TDs a returner PLAYER scores. A box built before it existed would
  # pay the returner for every pick-six and fumble return, so say so loudly.
  if (!"st_td" %in% names(DSTB)) {
    warning("nfl_dst_box has no st_td column (stale data): returners will be credited ",
            "every defensive TD. Rebuild with GTS/NFL/R/dst.R build_dst_box(refresh = TRUE).")
    DSTB[, st_td := def_td]
  }
  dst_cols <- c("def_sacks", "def_int", "def_fum_rec", "def_td", "st_td", "def_block", "def_safety", "pa", "pf")

  # per-sim DST line for a drawn-game identity (the defence paired with that
  # offence in the real game). NO EXTRA DRAW -- same game_id the offence used.
  dst_for <- function(team_ids) {
    S <- data.table(game_id = draw$game_id, def_team = team_ids)
    D <- DSTB[S, on = .(game_id, def_team)]
    for (cc in setdiff(dst_cols, "pa")) D[is.na(get(cc)), (cc) := 0]
    D[, ret_td := def_td][]
  }
  dl_fav <- dst_for(draw$fteam)   # our fav team's defence in the drawn game
  dl_dog <- dst_for(draw$dteam)

  # ---- per-team setup ------------------------------------------------------
  setup <- lapply(c(fav, dog), function(tm) {
    side_ev  <- if (tm == fav) "f" else "d"
    pool_tm  <- if (tm == fav) draw$fteam else draw$dteam
    tr <- TT[team == tm]
    P  <- PL[team == tm]
    # catchers = any band mass; runners = carry_usage > 0; passers = pass_share > 0
    R <- P[pos %in% c("WR", "TE", "RB")]
    if (nrow(R)) R <- R[rowSums(as.matrix(R[, ..NFL_BAND_COLS])) > 0]
    S <- P[carry_usage > 0]
    Q <- P[pass_share > 0]
    list(tm = tm, side = side_ev, pool_tm = pool_tm,
         rec = R, rsh = S, qbs = Q,
         qb = if (nrow(Q)) Q$player[1] else NA_character_,
         pb    = nfl_catch_pb(R),
         pb_rz = nfl_rz_pb(R),
         k = tr$kicker, pr = tr$punt_returner, kr = tr$kick_returner,
         scr = if ("scr_rate" %in% names(tr)) as.numeric(tr$scr_rate[1]) else NA_real_,
         dst_id = if (!is.na(tr$dst) && nzchar(trimws(tr$dst))) tr$dst else tm,
         dl = if (tm == fav) dl_fav else dl_dog,
         pint_src = if (tm == fav) dl_dog else dl_fav,   # our QB's INTs = opp defence's picks
         who = { w <- unique(c(R$player, S$player, Q$player,
                               tr$kicker, tr$punt_returner, tr$kick_returner))
                 w[!is.na(w) & w != ""] })
  })
  names(setup) <- c(fav, dog)

  say(sprintf("simulating %s games", format(n_sims, big.mark = ",")), 0.2)
  out <- vector("list", length(setup))

  for (si in seq_along(setup)) {
    cf <- setup[[si]]; tm <- cf$tm
    R <- cf$rec; S <- cf$rsh; QB <- cf$qbs
    nR <- nrow(R); nS <- nrow(S); nQ <- nrow(QB)

    pos <- setNames(rep("WR", length(cf$who)), cf$who)
    if (nR) pos[R$player] <- R$pos
    if (nS) pos[S$player] <- fifelse(S$pos == "QB", "QB", "RB")
    if (nQ) pos[QB$player] <- "QB"
    if (!is.na(cf$k)) pos[cf$k] <- "K"
    miss <- setdiff(cf$who, names(pos)); if (length(miss)) pos[miss] <- "WR"

    # ---- gather every drawn game's events for this side, one shot ----------
    sel <- BLK[data.table(game_id = draw$game_id, posteam = cf$pool_tm)][, sim := .I]
    sel[is.na(s), `:=`(s = 1L, e = 0L)]
    lens <- pmax(sel$e - sel$s + 1L, 0L)
    E2 <- EV[rep(sel$s, lens) + sequence(lens) - 1L]
    E2[, sim := rep(sel$sim, lens)]

    cmpE  <- E2[kind == NFL_EVT_CMP,  .(sim, yds, td, rz)]
    runE  <- E2[kind == NFL_EVT_RUN,  .(sim, yds, td, gl, sy, qr, sc, sr)]
    fgv   <- rep(0, n_sims)
    fgg   <- E2[kind == NFL_EVT_FG & !is.na(made) & made == 1L,
                .(fg = sum(nfl_fg_points(ytg))), by = sim]
    if (nrow(fgg)) fgv[fgg$sim] <- fgg$fg

    rec <- if (nR) nfl_deal_receiving(cmpE, cf$pb, cf$pb_rz, R$player, n_sims = n_sims) else NULL
    qb_rt <- if (qb_routing) cf$qb else NA_character_
    rsh <- if (nS || !is.na(qb_rt))
      nfl_deal_rushing(runE, S[, .(carry_usage, sy_share, gl_share)], S$player, n_sims = n_sims,
                       qb = qb_rt, qb_scr = cf$scr,
                       ypc = if ("ypc_target" %in% names(S)) S$ypc_target else NULL) else NULL

    # ---- assemble the (sim x player) grid --------------------------------
    D <- CJ(sim = seq_len(n_sims), player = cf$who, sorted = FALSE)
    if (!is.null(rec)) D <- merge(D, rec, by = c("sim", "player"), all.x = TRUE)
    if (!is.null(rsh)) D <- merge(D, rsh, by = c("sim", "player"), all.x = TRUE)
    for (cl in c("rec", "ryds", "rtd", "rec_b5", "rec_rz", "car", "cyds", "ctd", "car_qr", "cyds_qr"))
      if (!cl %in% names(D)) D[, (cl) := 0] else D[is.na(get(cl)), (cl) := 0]
    D[, `:=`(pyds = 0, ptd = 0, pint = 0, fgp = 0, xp = 0, rettd = 0L, fum = 0L,
             is_dst = FALSE,
             def_sacks = 0, def_int = 0, def_fum_rec = 0, def_td = 0,
             def_block = 0, def_safety = 0, pa = NA_real_)]

    # passing line -> the first QB. yards / TDs come from the drawn game (they
    # equal the summed dealt receiving line by construction); INTs come from the
    # opponent's drawn defensive box.
    if (!is.na(cf$qb)) {
      pv  <- draw[[paste0(cf$side, "pass_yds")]]
      ptv <- draw[[paste0(cf$side, "pass_td")]]
      inv <- cf$pint_src$def_int
      D[player == cf$qb, `:=`(pyds = pv[sim], ptd = ptv[sim], pint = inv[sim])]
    }

    # kicker: FG points as they were kicked + one XP per touchdown THIS TEAM scores
    # (v1 approximation -- slim carries no XP event; missed XP / 2pt not modelled).
    # That is its offensive TDs plus the TDs its own defence / special teams score
    # (the drawn game's def_td, the same events the DST row and returner slot score):
    # a defensive TD's XP goes to the scoring team's kicker, never the offence's.
    if (!is.na(cf$k)) {
      tdv <- D[, .(t = sum(rtd) + sum(ctd)), by = sim]
      xpv <- rep(0, n_sims); xpv[tdv$sim] <- tdv$t
      xpv <- xpv + cf$dl$ret_td
      D[player == cf$k, `:=`(fgp = fgv[sim], xp = xpv[sim])]
    }

    # return TDs: the drawn game's SPECIAL-TEAMS return-TD count (punt / kickoff /
    # FG-block returns), credited to ONE returner slot (KR first, else PR) at +6
    # each. The DST row scores those AND the pick-sixes / fumble returns (ret_td);
    # a returner is an offensive player and gets none of the defensive ones.
    ret_slot <- if (!is.na(cf$kr) && nzchar(cf$kr)) cf$kr
                else if (!is.na(cf$pr) && nzchar(cf$pr)) cf$pr else NA_character_
    if (!is.na(ret_slot)) {
      rtv <- cf$dl$st_td
      D[player == ret_slot, rettd := rettd + rtv[sim]]
    }

    # fumbles lost: the drawn game's count (our fumbles lost = the opponent
    # defence's fumble recoveries), spread across assigned touches by the
    # per-touch weights. Vectorised by cumulative weight within each sim.
    flv <- cf$pint_src$def_fum_rec
    D[, tch := rec + car]
    if (!is.na(cf$qb)) D[player == cf$qb, tch := tch + 25]
    D[, fwt := tch * unname(NFL_FUM_RATE[pos[player]])]
    D[is.na(fwt), fwt := 0]
    setorder(D, sim)
    D[, cw := cumsum(fwt), by = sim]
    tw <- D[, .(tw = max(cw)), by = sim]$tw
    hit <- rep(seq_len(n_sims), pmax(round(flv), 0L))
    hit <- hit[tw[hit] > 0]
    if (length(hit)) {
      nW <- length(cf$who)
      u  <- runif(length(hit)) * tw[hit]
      cwv <- D$cw
      offs <- (hit - 1L) * nW
      w <- offs + vapply(seq_along(hit), function(j)
             which.max(cwv[(offs[j] + 1L):(offs[j] + nW)] >= u[j]), 1L)
      D[, fum := tabulate(w, nbins = nrow(D))]
    }
    D[, c("tch", "fwt", "cw") := NULL]

    # ---- the DST row -----------------------------------------------------
    dl <- cf$dl
    Ddst <- data.table(sim = seq_len(n_sims), player = cf$dst_id,
                       rec = 0, ryds = 0, rtd = 0, rec_b5 = 0, rec_rz = 0,
                       car = 0, cyds = 0, ctd = 0, car_qr = 0, cyds_qr = 0,
                       pyds = 0, ptd = 0, pint = 0, fgp = 0, xp = 0, rettd = 0L, fum = 0L,
                       is_dst = TRUE,
                       def_sacks = dl$def_sacks, def_int = dl$def_int,
                       def_fum_rec = dl$def_fum_rec, def_td = dl$def_td,
                       def_block = dl$def_block, def_safety = dl$def_safety,
                       pa = dl$pa)
    D[, team := tm]; Ddst[, team := tm]
    out[[si]] <- rbindlist(list(D, Ddst), use.names = TRUE, fill = TRUE)
    say(sprintf("%s dealt", tm), 0.2 + 0.6 * si / length(setup))
  }

  say("scoring", 0.85)
  A <- rbindlist(out, use.names = TRUE, fill = TRUE)
  setnames(A, "sim", "SimID")
  # second-half contests pay the yardage bonuses at half the marks and use their own points-allowed tiers
  h2_mode <- "h1_margin_home" %in% names(G) && "h1marg" %in% names(Gp)
  A[, DKScore := round(nfl_score_lines(A, "DK", half = h2_mode), 3)]
  A[, FDScore := round(nfl_score_lines(A, "FD"), 3)]

  # ---- position + metadata --------------------------------------------------
  # DK ids / salaries: FLEX slot dkid|dk_id|dk_id_util, CAPTAIN slot (a
  # DIFFERENT DK number, ~1.5x salary) dkcid|dk_id_cpt. FanDuel mirrors it for
  # classic + FD MVP. `cptown`/`mvpown` are captain/MVP-slot ownership -- the
  # Portfolio Builder splits ownership/leverage by premium vs flex slot when
  # present (see app.R make_filtered_exposure). Factored into nfl_build_meta()
  # so nfl_reslice_for_lineups() can rebuild pricing for a different
  # multi-slate contest without re-simulating.
  meta <- nfl_build_meta(PL, TT, input_data$projections, valid_players = unique(A$player))

  sim_results <- A[, .(SimID, Player = player, Team = team,
                       DKScore, FDScore)]
  sim_results <- merge(sim_results, meta[, .(Player, DKSalary, DKID, FDSalary)],
                       by = "Player", all.x = TRUE, sort = FALSE)
  sim_results[, DKOwn := 0]

  projections <- A[, .(DKProj = round(mean(DKScore), 2), FDProj = round(mean(FDScore), 2)),
                   by = .(Player = player)]

  say("summaries", 0.93)
  sv <- nfl_sport_visuals(A, meta, draw, fav, dog, total, spread, r, nrow(Gp), n_sims, slate_type)
  # the drawn game per SimID, for acceptance checks / debugging (small: n_sims rows)
  sv$draw <- data.table(SimID = seq_len(n_sims), game_id = draw$game_id,
                        fav = fav, dog = dog, fteam = draw$fteam, dteam = draw$dteam,
                        fpass_yds = draw$fpass_yds, dpass_yds = draw$dpass_yds,
                        fcarries = draw$fcarries, dcarries = draw$dcarries,
                        fcmp = draw$fcmp, dcmp = draw$dcmp,
                        frush_yds = draw$frush_yds, drush_yds = draw$drush_yds,
                        ptsF = draw$ptsF, ptsD = draw$ptsD)
  # Engine review (stat_quantiles.R): per-player / per-team stat quantiles. Off unless the review's
  # re-sim worker sets options(gts.stat_quantiles = TRUE); reads A and draw, draws no random numbers.
  if (exists("gts_stat_q_on") && gts_stat_q_on())
    sv <- gts_stat_attach(sv, function() {
      tg <- A[is_dst == FALSE, .(rec = sum(rec), rec_yds = sum(ryds), car = sum(car), rush_yds = sum(cyds),
                                 pass_yds = sum(pyds), pass_td = sum(ptd), off_td = sum(rtd) + sum(ctd)), by = .(SimID, team)]
      pts <- data.table(SimID = seq_len(n_sims), f = draw$ptsF, d = draw$ptsD)
      tg[pts, points := fifelse(team == fav, i.f, i.d), on = "SimID"]
      list(gts_stat_summ(A[is_dst == FALSE], c(Player = "player", Team = "team"),
             list(rec = "rec", rec_yds = "ryds", rec_td = "rtd", car = "car", rush_yds = "cyds", rush_td = "ctd",
                  pass_yds = "pyds", pass_td = "ptd", int = "pint", fum = "fum", ret_td = "rettd", kick_pts = quote(fgp + xp),
                  any_td = quote(rtd + ctd + rettd), dk_fpts = "DKScore"),
             "player", list(rec_yds = 100, rush_yds = 100, pass_yds = 300, any_td = 1:2, rec = c(5, 8))),
           gts_stat_summ(A[is_dst == TRUE], c(Player = "player", Team = "team"),
             list(def_sacks = "def_sacks", def_int = "def_int", def_fum_rec = "def_fum_rec", def_td = "def_td",
                  pa = "pa", dk_fpts = "DKScore"), "player"),
           gts_stat_summ(tg, c(Team = "team"),
             list(points = "points", rec = "rec", rec_yds = "rec_yds", car = "car", rush_yds = "rush_yds",
                  pass_yds = "pass_yds", pass_td = "pass_td", off_td = "off_td"), "team"),
           gts_stat_summ(data.table(SimID = seq_len(n_sims), game = paste(sort(unique(A$team)), collapse = " vs "), total = draw$ptsF + draw$ptsD,
                                    margin = draw$ptsF - draw$ptsD, fav_pts = draw$ptsF, dog_pts = draw$ptsD,
                                    fav_pass_yds = draw$fpass_yds, dog_pass_yds = draw$dpass_yds, fav_cmp = draw$fcmp, dog_cmp = draw$dcmp,
                                    fav_carries = draw$fcarries, dog_carries = draw$dcarries, fav_rush_yds = draw$frush_yds, dog_rush_yds = draw$drush_yds), c(Game = "game"),
             list(total = "total", margin = "margin", fav_pts = "fav_pts", dog_pts = "dog_pts",
                  fav_pass_yds = "fav_pass_yds", dog_pass_yds = "dog_pass_yds", fav_cmp = "fav_cmp", dog_cmp = "dog_cmp",
                  fav_carries = "fav_carries", dog_carries = "dog_carries", fav_rush_yds = "fav_rush_yds", dog_rush_yds = "dog_rush_yds"),
             "game", list(total = c(40, 50, 60), margin = c(7, 14))))
    })

  say("done", 1)
  res <- list(sim_results = sim_results, metadata = meta, projections = projections,
              sport_visuals = sv)
  if (isTRUE(keep_components)) {
    ccols <- intersect(c("SimID", "player", "team", "is_dst", "rec", "ryds", "rtd",
                         "rec_b5", "rec_rz", "car", "cyds", "ctd", "car_qr", "cyds_qr", "pyds", "ptd", "pint",
                         "fgp", "xp", "rettd", "fum", "def_sacks", "def_int", "def_fum_rec",
                         "def_td", "def_block", "pa", "DKScore", "FDScore"), names(A))
    res$sim_components <- A[, ..ccols]
  }
  res
}

# =============================================================================
# sport_visuals -- the read-back tables. A subset of CFB's set, plus FD.
# =============================================================================
nfl_sport_visuals <- function(A, meta, draw, fav, dog, total, spread, r, pool_n, n_sims, slate_type) {
  P <- A[is_dst == FALSE]
  stat_line <- P[, .(
      Rec = round(mean(rec), 2), RecYds = round(mean(ryds), 1), RecTD = round(mean(rtd), 3),
      Car = round(mean(car), 2), RushYds = round(mean(cyds), 1), RushTD = round(mean(ctd), 3),
      PassYds = round(mean(pyds), 1), PassTD = round(mean(ptd), 3), INT = round(mean(pint), 3),
      RetTD = round(mean(rettd), 4), Fum = round(mean(fum), 3),
      DK = round(mean(DKScore), 2), FD = round(mean(FDScore), 2),
      Floor = round(as.numeric(quantile(DKScore, .25)), 1),
      Ceil  = round(as.numeric(quantile(DKScore, .90)), 1),
      Bust = round(100 * mean(DKScore < 3), 1), Boom = round(100 * mean(DKScore >= 20), 1)),
    by = .(Player = player, Team = team)]
  dst_line <- A[is_dst == TRUE, .(
      Sacks = round(mean(def_sacks), 2), INT = round(mean(def_int), 2),
      FumRec = round(mean(def_fum_rec), 2), DefTD = round(mean(def_td), 3),
      PA = round(mean(pa, na.rm = TRUE), 1),
      DK = round(mean(DKScore), 2), FD = round(mean(FDScore), 2)),
    by = .(Player = player, Team = team)]
  stat_line <- merge(stat_line, meta[, .(Player, Pos)], by = "Player", all.x = TRUE)
  setorder(stat_line, -DK)

  team_line <- P[, .(Rec = sum(rec), RecYds = sum(ryds), RecTD = sum(rtd),
                     Car = sum(car), RushYds = sum(cyds), RushTD = sum(ctd),
                     PassYds = sum(pyds), PassTD = sum(ptd), INT = sum(pint), Fum = sum(fum),
                     KickPts = sum(fgp + xp)),
                 by = .(SimID, team)][
                 , .(Rec = round(mean(Rec), 1), RecYds = round(mean(RecYds)),
                     Car = round(mean(Car), 1), RushYds = round(mean(RushYds)),
                     PassYds = round(mean(PassYds)),
                     PassTD = round(mean(PassTD), 2), RushTD = round(mean(RushTD), 2),
                     INT = round(mean(INT), 2), Fum = round(mean(Fum), 2),
                     KickPts = round(mean(KickPts), 1)),
                 by = .(Team = team)]
  team_line[, `:=`(Implied = fifelse(Team == fav,
                     round(total / 2 - spread / 2, 1),   # spread is home-relative; fav implied
                     round(total / 2 + spread / 2, 1)),
                   ScrimYds = RecYds + RushYds)]
  # the favourite's implied points regardless of home/away:
  fav_imp <- total / 2 + abs(spread) / 2
  team_line[, Implied := fifelse(Team == fav, round(fav_imp, 1), round(total - fav_imp, 1))]
  team_line[, PassShare := round(PassYds / pmax(PassYds + RushYds, 1), 3)]
  setcolorder(team_line, c("Team", "Implied", "ScrimYds", "PassShare"))

  components <- P[, .(
      Receptions = round(mean(rec) * 1.0, 2),
      RecYards   = round(mean(ryds) * 0.1, 2),
      RecTDs     = round(mean(rtd) * 6, 2),
      RushYards  = round(mean(cyds) * 0.1, 2),
      RushTDs    = round(mean(ctd) * 6, 2),
      PassYards  = round(mean(pyds) * 0.04, 2),
      PassTDs    = round(mean(ptd) * 4, 2),
      Kicking    = round(mean(fgp + xp), 2),
      ReturnTDs  = round(mean(rettd) * 6, 2),
      Turnovers  = round(mean(pint * -1 + fum * -1), 2),
      DK_Total   = round(mean(DKScore), 2)),
    by = .(Player = player, Team = team)][order(-DK_Total)]

  rates <- P[, .(
      AnyTD    = round(100 * mean((rtd + ctd + rettd) >= 1), 1),
      MultiTD  = round(100 * mean((rtd + ctd + rettd) >= 2), 1),
      Rec100   = round(100 * mean(ryds >= 100), 1),
      Rush100  = round(100 * mean(cyds >= 100), 1),
      Pass300  = round(100 * mean(pyds >= 300), 1),
      Blank    = round(100 * mean(rec == 0 & car == 0 & pyds == 0 & fgp == 0), 1)),
    by = .(Player = player, Team = team)]
  rates <- merge(rates, stat_line[, .(Player, Pos, DK)], by = "Player", all.x = TRUE)
  setorder(rates, -DK)

  ptsv <- data.table(SimID = seq_len(n_sims), f = draw$ptsF, d = draw$ptsD)
  tg <- P[, .(PassYds = sum(pyds), RushYds = sum(cyds), Rec = sum(rec),
              TotalTD = sum(rtd) + sum(ctd)), by = .(SimID, team)]
  tg[ptsv, Points := fifelse(team == fav, i.f, i.d), on = "SimID"]
  tg[, ScrimYds := PassYds + RushYds]
  TEAM_METRICS <- c("Points", "ScrimYds", "PassYds", "RushYds", "Rec", "TotalTD")
  for (cc in TEAM_METRICS) tg[[cc]] <- as.numeric(tg[[cc]])
  team_spread <- melt(tg, id.vars = c("SimID", "team"), measure.vars = TEAM_METRICS,
                      variable.name = "Metric", value.name = "V")[
    , .(Mean = round(mean(V), 1), P10 = round(quantile(V, .1), 1),
        P25 = round(quantile(V, .25), 1), Median = round(median(V), 1),
        P75 = round(quantile(V, .75), 1), P90 = round(quantile(V, .9), 1)),
    by = .(Team = team, Metric)]

  score_dist <- rbind(
    stat_line[, .(Player, Team, Pos, Mean = DK, Floor, Ceil, Bust, Boom)],
    dst_line[, .(Player, Team, Pos = "DST", Mean = DK, Floor = NA_real_, Ceil = NA_real_,
                 Bust = NA_real_, Boom = NA_real_)], fill = TRUE)[order(-Mean)]

  list(stat_line = stat_line, dst_line = dst_line, team_line = team_line,
       components = components, rates = rates, team_spread = team_spread,
       score_dist = score_dist,
       pool_size = pool_n, n_sims = n_sims, ess = round(r$ess),
       slate_type = slate_type,
       market = sprintf("%s slate | fav %s | total %.1f, spread %+.1f (home-rel)",
                        slate_type, fav, total, spread),
       pool_total = round(r$total, 1), pool_margin = round(r$margin, 1),
       asked_total = round(r$target$total, 2))
}

# =============================================================================
# CLASSIC (multi-game full slate) -- N two-team sims stacked in a shared SimID
# space (the games are independent, so SimID k is one Monte-Carlo world across
# the card). Adds GameKey / StartOrder for the classic optimiser. Mirrors
# run_cfb_classic_simulation.
# =============================================================================
run_nfl_classic_simulation <- function(input_data, n_sims = 10000, config = NULL,
                                       progress_callback = NULL, keep_components = FALSE,
                                       seed = NULL) {
  if (is.null(n_sims) || is.na(n_sims)) n_sims <- 10000
  # the pool data carried in the sheet (if any) wins over nfl_data/ for this run only
  if (!is.null(input_data$engine_data_dir) && dir.exists(input_data$engine_data_dir)) {
    .nfl_opt <- options(nfl.data_dir = input_data$engine_data_dir, nfl.db_dir = input_data$engine_data_dir)
    on.exit(options(.nfl_opt), add = TRUE)
  }
  G   <- copy(as.data.table(input_data$game))
  TT  <- as.data.table(input_data$team)
  PL  <- copy(as.data.table(input_data$players))
  PRJ <- input_data$projections
  if (!"start_order" %in% names(G) || anyNA(G$start_order)) G[, start_order := seq_len(.N)]
  setorder(G, start_order)
  ng <- nrow(G)

  say <- function(msg, frac = NULL) {
    if (is.function(progress_callback)) try(progress_callback(msg, frac), silent = TRUE)
    message("[nfl-classic] ", msg)
  }

  sr <- vector("list", ng); md <- vector("list", ng)
  pj <- vector("list", ng); vis <- vector("list", ng); cp <- vector("list", ng)

  # One fetch for the whole card, not one per game -- Pinnacle's board covers
  # every game at once, so 12 calls would be 11 wasted round-trips.
  # QB lines come from each game's row on the sheet (run_nfl_simulation); no live fetch (5 Oct 2026).
  props <- NULL

  for (i in seq_len(ng)) {
    gi  <- G[i]; tms <- c(gi$away, gi$home); gkey <- paste(gi$away, gi$home)
    say(sprintf("game %d/%d  %s", i, ng, gkey), (i - 1) / ng)
    sub <- list(game = gi, team = TT[team %in% tms], players = PL[team %in% tms],
                projections = PRJ)
    gp <- if (is.function(progress_callback))
            function(m, f) try(progress_callback(sprintf("game %d/%d: %s", i, ng, m),
                                                 (i - 1 + (f %||% 0)) / ng), silent = TRUE) else NULL
    res <- run_nfl_simulation(sub, n_sims = n_sims, config = config, progress_callback = gp,
                              keep_components = keep_components, .slate_type = "classic",
                              .props = props,
                              seed = if (is.null(seed)) NULL else as.integer(seed) + i)
    so <- as.integer(gi$start_order)
    sr[[i]] <- as.data.table(res$sim_results)[, `:=`(GameKey = gkey, StartOrder = so)]
    md[[i]] <- as.data.table(res$metadata)[,   `:=`(GameKey = gkey, StartOrder = so)]
    pj[[i]] <- as.data.table(res$projections)
    vis[[i]] <- res$sport_visuals
    if (isTRUE(keep_components) && !is.null(res$sim_components)) {
      cc <- res$sim_components; cc[, GameKey := gkey]; cp[[i]] <- cc
    }
  }

  say("combining", 0.95)
  sim_results <- rbindlist(sr, fill = TRUE)
  metadata    <- rbindlist(md, fill = TRUE)
  projections <- rbindlist(pj, fill = TRUE)
  sim_results <- sim_results[!is.na(Player) & Player != ""]
  metadata    <- metadata[!is.na(Player) & Player != ""]
  if (nrow(projections)) projections <- projections[!is.na(Player) & Player != ""]

  vk <- c("stat_line", "dst_line", "team_line", "components", "rates", "team_spread", "score_dist",
          if (exists("gts_stat_q_on") && gts_stat_q_on()) c("stat_quantiles", "stat_thresholds"))   # Engine review only
  sv <- list()
  for (k in vk)
    sv[[k]] <- rbindlist(lapply(seq_along(vis), function(j) {
      d <- vis[[j]][[k]]
      if (is.null(d) || !nrow(d)) return(NULL)
      as.data.table(copy(d))[, Game := vis[[j]]$market][]
    }), fill = TRUE)
  ess_all <- vapply(vis, function(v) as.numeric(v$ess %||% NA_real_), 0)
  sv$pool_size <- vis[[1]]$pool_size
  sv$n_sims    <- n_sims
  sv$ess       <- suppressWarnings(min(ess_all, na.rm = TRUE))
  sv$slate_type <- "classic"
  sv$market    <- sprintf("%d-game classic slate | worst-matched game ESS %s",
                          ng, format(round(sv$ess), big.mark = ","))

  say("done", 1)
  out <- list(sim_results = sim_results, metadata = metadata,
              projections = projections, sport_visuals = sv)
  if (isTRUE(keep_components))
    out$sim_components <- rbindlist(cp[!vapply(cp, is.null, logical(1))], fill = TRUE)
  out
}
