# =============================================================================
# NFL 2H -- DraftKings "In-Game Showdown H2": captain + 5 on second-half (and OT)
# scoring only. Its own sport: the input sheet is built at halftime from the
# first half, the score, the live line and the pre-game shares, and carries
# everything the sim needs.
#
# Sheet tabs
#   h2_game     one row: away, home, score, line used, when built
#   h2_players  one row per player: proj (second-half DK mean), role (QB1, WR2 ...),
#               flex/captain salary and DK id, ownership estimate. `proj` can be edited.
#   h2_analogs  one row per similar past game; columns <away|home>_<role> hold how that
#               role did against its expectation in that game's second half
#               (a ratio; for DST a points difference).
# Each sim picks one past game, so teammates, opponents and defences move together
# the way they did in real games.
# =============================================================================

# Sim Results table for NFL 2H: what happened in the first half, then the second-half projection and range.
nfl2h_projection_table <- function(sim, meta, score_col = "DKScore") {
  r <- sim[, .(p = mean(get(score_col)), lo = quantile(get(score_col), 0.1, names = FALSE),
               md = median(get(score_col)), hi = quantile(get(score_col), 0.9, names = FALSE)), by = Player]
  x <- merge(meta[, .(Player, Team, Pos, Salary = DKSalary, H1Pts, H1Tgt, H1Car, PregameFull)], r, by = "Player")
  data.table::setorder(x, -p)
  x[, .(Player, Team, Pos, Salary, "1H Pts" = round(H1Pts, 1), "1H Tgt" = H1Tgt, "1H Car" = H1Car,
        "2H Proj" = round(p, 1), "2H P10" = round(lo, 1), "2H Median" = round(md, 1), "2H P90" = round(hi, 1),
        "Pregame (full game)" = round(PregameFull, 1))]
}

read_nfl2h_input <- function(file_path) {
  rd <- function(s) data.table::as.data.table(readxl::read_excel(file_path, sheet = s))
  x <- list(game = rd("h2_game"), players = rd("h2_players"), analogs = rd("h2_analogs"))
  # sheets built for the full-game engine also carry its input (second-half shares, halftime state, 2H line)
  if (all(c("h2e_game", "h2e_team", "h2e_players") %in% readxl::excel_sheets(file_path)))
    x$engine <- list(game = rd("h2e_game"), team = rd("h2e_team"), players = rd("h2e_players"), projections = NULL, engine_data_dir = NULL)
  x
}

# The full-game engine run on second halves: every sim deals its own carries, catches and touchdowns from a drawn
# past second half (pool in nfl_data_2h/, matched on the 2H line and the halftime state). Returns sims x players.
nfl2h_engine_matrix <- function(engine_input, P, n_sims, progress_callback = NULL, seed = NULL) {
  dir <- getOption("nfl2h.data_dir", "nfl_data_2h")
  if (!dir.exists(dir)) stop("NFL 2H: second-half data folder not found: ", dir)
  old <- options(nfl.data_dir = dir, nfl.db_dir = dir); on.exit(options(old), add = TRUE)
  r <- run_nfl_simulation(engine_input, n_sims, progress_callback = progress_callback, seed = seed)
  W <- data.table::dcast(r$sim_results, SimID ~ Player, value.var = "DKScore", fun.aggregate = sum)
  S <- matrix(0, n_sims, nrow(P), dimnames = list(NULL, P$player))
  hit <- intersect(P$player, names(W))
  S[, hit] <- as.matrix(W[, hit, with = FALSE])
  # the defence can be listed under a different name than the engine's team code
  for (i in which(P$pos == "DST" & !P$player %in% hit)) {
    nm <- r$metadata$Player[r$metadata$Pos == "DST" & r$metadata$Team == P$team[i]]
    if (length(nm) == 1 && nm %in% names(W)) S[, i] <- W[[nm]]
  }
  S
}

run_nfl2h_simulation <- function(input_data, n_sims = 25000, config = NULL, progress_callback = NULL, seed = NULL) {
  say <- function(msg, frac) if (is.function(progress_callback)) try(progress_callback(msg, frac), silent = TRUE)
  if (is.null(n_sims) || is.na(n_sims)) n_sims <- 25000
  if (!is.null(seed)) set.seed(seed)
  g  <- data.table::as.data.table(input_data$game)
  P  <- data.table::copy(data.table::as.data.table(input_data$players))
  A  <- data.table::as.data.table(input_data$analogs)
  need <- c("player", "team", "pos", "role", "proj", "salary_util", "salary_cpt", "dk_id_util", "dk_id_cpt")
  if (!all(need %in% names(P))) stop("NFL 2H: h2_players is missing: ", paste(setdiff(need, names(P)), collapse = ", "))
  blank <- P[is.na(salary_util) | is.na(salary_cpt) | is.na(dk_id_util) | is.na(dk_id_cpt) | !nzchar(as.character(dk_id_cpt)) | !nzchar(as.character(dk_id_util))]
  if (nrow(blank)) stop("NFL 2H: blank DK id or salary for ", paste(blank$player, collapse = ", "))
  P <- P[!is.na(proj)]
  for (cc in c("dkown", "cptown")) if (!cc %in% names(P)) P[, (cc) := 0]
  away <- g$away[1]

  n <- nrow(P)
  if (!is.null(input_data$engine)) {
    S <- nfl2h_engine_matrix(input_data$engine, P, n_sims, progress_callback, seed)
    if (any(colSums(S != 0) == 0 & P$proj > 1))
      stop("NFL 2H: the engine gave no scores to ", paste(P$player[colSums(S != 0) == 0 & P$proj > 1], collapse = ", "))
  } else {
  say("drawing second halves", 0.2)
  idx <- sample.int(nrow(A), n_sims, replace = TRUE)
  S <- matrix(0, n_sims, n)
  cols <- paste(ifelse(P$team == away, "away", "home"), P$role, sep = "_")
  miss <- setdiff(cols, names(A))
  if (length(miss)) stop("NFL 2H: h2_analogs has no column ", paste(miss, collapse = ", "))
  seen <- character()
  for (i in seq_len(n)) {
    r <- A[[cols[i]]]
    # a second player sharing the last role (a fifth receiver) gets his own draw
    v <- if (cols[i] %in% seen) sample(r, n_sims, replace = TRUE) else r[idx]
    seen <- c(seen, cols[i])
    S[, i] <- if (P$pos[i] == "DST") pmax(P$proj[i] + v - mean(r), -4) else v / max(mean(r), 0.05) * P$proj[i]
    if (i %% 8 == 0) say("drawing second halves", 0.2 + 0.6 * i / n)
  }
  # Past games repeat across 25k sims, so the same few lineups would win every repeat. A small per-player wobble
  # (+-15%, mean unchanged) makes each sim its own game, as in the full-game engine, and keeps the correlations.
  skill <- which(P$pos != "DST")
  S[, skill] <- S[, skill] * exp(matrix(rnorm(n_sims * length(skill), -0.15^2 / 2, 0.15), n_sims))
  }
  S <- round(S, 2)

  say("summaries", 0.9)
  meta <- P[, .(Player = player, Team = team, Pos = pos,
                DKSalary = as.numeric(salary_util), DKID = as.character(dk_id_util), DKCID = as.character(dk_id_cpt),
                DKOwn = as.numeric(dkown), CPTOwn = as.numeric(cptown), DKProj = round(if (is.null(input_data$engine)) as.numeric(proj) else colMeans(S), 2),
                FDSalary = NA_real_, FDID = NA_character_)]
  # first-half actuals and the pre-game full-game number, for the Sim Results screen
  has <- function(cc) if (cc %in% names(P)) as.numeric(P[[cc]]) else rep(NA_real_, n)
  meta[, `:=`(H1Pts = has("h1_dk"), H1Tgt = has("h1_tgt"), H1Car = has("h1_car"), PregameFull = has("pre_proj"))]
  sim_results <- data.table::data.table(SimID = rep(seq_len(n_sims), n), Player = rep(meta$Player, each = n_sims),
                                        Team = rep(meta$Team, each = n_sims), DKScore = as.vector(S), FDScore = 0,
                                        DKSalary = rep(meta$DKSalary, each = n_sims), DKID = rep(meta$DKID, each = n_sims), DKOwn = 0)
  projections <- meta[, .(Player, DKProj, FDProj = 0)]
  list(sim_results = sim_results, metadata = meta, projections = projections, sport_visuals = NULL)
}
