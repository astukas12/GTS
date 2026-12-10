# ============================================================================
# MMA SIMULATION ENGINE
# Golden Ticket Sims - Universal App
# ============================================================================
#
# APPROACH: Deterministic sim allocation
#   - Each fight has outcome probabilities (R1, R2, R3, Decision, etc.)
#     that sum to 100% across both fighters
#   - Instead of random sampling, we allocate n_sims proportionally:
#     if R1 prob = 28%, exactly round(0.28 * n_sims) sims get that outcome
#   - Scores are sampled from the percentile distributions for each outcome
#   - Each fight is independent; results are combined into one sim_results table
#
# ============================================================================

library(data.table)

# ============================================================================
# WIN BONUS LOOKUP
# ============================================================================

# Winner/loser base-score correlation (added 9 Dec 2026, backtested in MMA/backtest_20261209/WL_CORR_FINDINGS.md).
# Fighters in one bout are not independent given the outcome: in R1 finishes both score more together (+), elsewhere slightly opposite (-).
# The loser's draws are re-ordered to a Gaussian-copula rank correlation with the winner's; each marginal is unchanged. Bouts stay independent.
# Rho by outcome = walk-forward, recency-weighted, shrunk estimates. Switch off: options(gts.mma_wl_corr = FALSE).
MMA_WL_RHO <- c(R1 = 0.188, QuickWin_R1 = -0.072, R2 = -0.059, R3 = -0.040, R4 = -0.078, R5 = -0.078,
                Decision3 = -0.098, Decision5 = 0.073)
# 5-round bouts (main events / titles) have their own rho for finishes, shrunk toward the pooled value (K = 60 fights)
MMA_WL_RHO5 <- c(R1 = 0.211, QuickWin_R1 = -0.101, R2 = -0.017, R3 = 0.026, R4 = -0.130, R5 = -0.130,
                 Decision5 = 0.086)
wl_reorder <- function(w, l_list, rho) {
  n <- length(w)
  if (n < 30L || is.na(rho) || abs(rho) < 1e-9) return(l_list)
  zw  <- qnorm(rank(w, ties.method = "random") / (n + 1))
  tgt <- rho * zw + sqrt(1 - rho^2) * rnorm(n)
  rk  <- rank(tgt, ties.method = "random")
  ord <- order(l_list[[1]])
  # same permutation for every score type (DK/FD): the loser at DK rank r is paired with the winner at target rank r
  lapply(l_list, function(l) l[ord][rk])
}
# Win bonus lookup tables (total bonus added to base fight action scores per outcome)
# Source: verified from original MMA app
DK_WIN_BONUSES <- list(
  "QuickWin_R1" = 115,
  "R1"          = 90,
  "R2"          = 70,
  "R3"          = 45,
  "R4"          = 40,
  "R5"          = 40,
  "Decision_R3" = 30, "Decision3" = 30,
  "Decision_R5" = 30, "Decision5" = 30,
  "Decision"    = 30
)

FD_WIN_BONUSES <- list(
  "QuickWin_R1" = 100,
  "R1"          = 100,
  "R2"          = 75,
  "R3"          = 50,
  "R4"          = 35,
  "R5"          = 25,
  "Decision_R3" = 20, "Decision3" = 20,
  "Decision_R5" = 20, "Decision5" = 20,
  "Decision"    = 20
)

get_win_bonus <- function(outcome, platform = "DK") {
  bonuses <- if (platform == "DK") DK_WIN_BONUSES else FD_WIN_BONUSES
  if (outcome %in% names(bonuses)) return(bonuses[[outcome]])
  return(0)
}

# ============================================================================
# VECTORIZED PERCENTILE SCORE SAMPLER
# ============================================================================

sample_scores_vectorized <- function(p5, p10, p25, p50, p75, p90, p95, n) {
  u  <- runif(n)
  lo <- ifelse(u < 0.10, p5,  ifelse(u < 0.25, p10, ifelse(u < 0.50, p25,
                                                           ifelse(u < 0.75, p50, ifelse(u < 0.90, p75, p90)))))
  hi <- ifelse(u < 0.10, p10, ifelse(u < 0.25, p25, ifelse(u < 0.50, p50,
                                                           ifelse(u < 0.75, p75, ifelse(u < 0.90, p90, p95)))))
  lo + runif(n) * (hi - lo)
}

# ============================================================================
# OUTCOME CATEGORY (for stacked bar visualization)
# ============================================================================

categorize_outcome <- function(outcome) {
  fcase(
    grepl("QuickWin", outcome),                                "QuickWin_R1",
    grepl("R1", outcome) & !grepl("Decision", outcome),        "R1 Finish",
    grepl("R2", outcome) & !grepl("Decision", outcome),        "R2 Finish",
    grepl("R3", outcome) & !grepl("Decision", outcome),        "R3 Finish",
    grepl("R4", outcome) & !grepl("Decision", outcome),        "R4 Finish",
    grepl("R5", outcome) & !grepl("Decision", outcome),        "R5 Finish",
    default = "Decision"
  )
}

# ============================================================================
# METADATA BUILDER
# ============================================================================

create_mma_metadata <- function(fights_data) {
  setDT(fights_data)
  # Helper: safely read a column that may not exist in the input
  col_or_na <- function(col, type = "numeric") {
    if (col %in% names(fights_data)) {
      if (type == "character") as.character(fights_data[[col]])
      else                     as.numeric(fights_data[[col]])
    } else {
      if (type == "character") NA_character_ else NA_real_
    }
  }
  
  # Build one row per player with all platform metadata
  # Use fights_data directly (already setDT) — one row per fighter
  player_lookup <- unique(fights_data, by = "Name")
  
  get_col <- function(col, type = "numeric") {
    if (col %in% names(player_lookup)) {
      v <- player_lookup[[col]]
      if (type == "character") as.character(v) else as.numeric(v)
    } else {
      if (type == "character") rep(NA_character_, nrow(player_lookup))
      else rep(NA_real_, nrow(player_lookup))
    }
  }
  
  meta <- data.table(
    Player   = as.character(player_lookup$Name),
    Opponent = as.character(player_lookup$Opponent),
    DKSalary = get_col("DKSalary"),
    DKID     = get_col("DKID", "character"),
    DKOwn    = get_col("DKOwn"),
    FDSalary = get_col("FDSalary"),
    FDID     = get_col("FDID", "character"),
    FDOwn    = get_col("FDOwn"),
    CPTID    = get_col("CPTID", "character"),
    SDID     = get_col("SDID", "character"),
    SDSalary = get_col("SDSal"),
    SDOwn    = get_col("SDOwn"),
    WinProb  = as.numeric(player_lookup$DeViggedProb)
  )
  
  cat(sprintf("  Metadata: %d players\n", nrow(meta)))
  meta
}

# ============================================================================
# MAIN SIMULATION FUNCTION
# ============================================================================

run_mma_simulation <- function(input_data, n_sims, config, progress_callback = NULL) {
  
  t_start <- proc.time()["elapsed"]
  cb <- function(detail, value) {
    if (!is.null(progress_callback)) progress_callback(detail, value)
    cat(sprintf("  [%.0f%%] %s\n", value * 100, detail)); flush.console()
  }
  cb("Starting...", 0.0)
  
  # --------------------------------------------------------------------------
  # Load and coerce data
  # --------------------------------------------------------------------------
  fights_data <- as.data.table(input_data$Fights)
  scores_data <- as.data.table(input_data$Scores)
  
  char_cols <- c("Name","Opponent","DKID","FDID","CPTID","SDID")
  for (col in intersect(char_cols, names(fights_data)))
    fights_data[, (col) := as.character(get(col))]
  
  num_cols_f <- c("DKSalary","FDSalary","DKOwn","FDOwn","SDSal","SDOwn",
                  "OriginalML","DeViggedProb",
                  "R1","QuickWin_R1","R2","R3","R4","R5","Decision")
  for (col in intersect(num_cols_f, names(fights_data)))
    fights_data[, (col) := as.numeric(get(col))]
  
  num_cols_s <- grep("_P5$|_P10$|_P25$|_P50$|_P75$|_P90$|_P95$|Winner_Prob",
                     names(scores_data), value = TRUE)
  for (col in num_cols_s)
    scores_data[, (col) := as.numeric(get(col))]
  
  # Canonical fight pairs (deduplicated)
  fight_pairs <- unique(fights_data[, .(Fighter1 = Name, Fighter2 = Opponent)])
  fight_pairs <- fight_pairs[Fighter1 < Fighter2]
  n_fights    <- nrow(fight_pairs)
  
  cb("Allocating outcomes...", 0.05)
  
  outcome_cols <- c("R1","QuickWin_R1","R2","R3","R4","R5","Decision")
  
  # We'll build one big plan table: each row = one outcome block for one fight
  plan_list <- vector("list", n_fights * length(outcome_cols) * 2)
  plan_idx  <- 1L
  global_sim_start <- 1L  # rolling SimID counter across ALL fights
  
  for (fi in seq_len(n_fights)) {
    f1 <- fight_pairs$Fighter1[fi]
    f2 <- fight_pairs$Fighter2[fi]
    
    row_f1 <- fights_data[Name == f1 & Opponent == f2]
    row_f2 <- fights_data[Name == f2 & Opponent == f1]
    
    # Each fight gets its own SimID space: 1..n_sims
    # (fights are independent; sim IDs only need to be consistent within a fight)
    fight_sim_counter <- 1L
    
    for (fighter_row in list(row_f1, row_f2)) {
      if (nrow(fighter_row) == 0) next
      winner <- fighter_row$Name
      loser  <- fighter_row$Opponent
      
      for (oc in outcome_cols) {
        prob <- fighter_row[[oc]]
        if (is.null(prob) || is.na(prob) || prob <= 0) next
        
        n_oc <- max(1L, round(prob * n_sims))
        
        # Exact outcome mapping: Fights col -> Scores Outcome value
        # MUST use exact match: grepl("R1") also hits "QuickWin_R1",
        # grepl("R3") also hits "Decision_R3" -> wrong base scores + wrong bonus
        # Map engine outcome name -> Scores sheet outcome name
        # Scores sheet uses Decision3/Decision5 (not Decision_R3/Decision_R5)
        is_5r <- !is.null(fighter_row$Rounds) && !is.na(fighter_row$Rounds) &&
          as.integer(fighter_row$Rounds) == 5L
        scores_outcome <- switch(oc,
                                 "R1"          = "R1",
                                 "QuickWin_R1" = "QuickWin_R1",
                                 "R2"          = "R2",
                                 "R3"          = "R3",
                                 "R4"          = "R4",
                                 "R5"          = "R5",
                                 "Decision"    = if (is_5r) "Decision5" else "Decision3",
                                 oc
        )
        score_rows <- scores_data[Winner == winner & Loser == loser &
                                    Outcome == scores_outcome]
        # Fallback: try alternate decision naming conventions
        if (nrow(score_rows) == 0 && oc == "Decision") {
          for (alt in c("Decision_R5","Decision_R3","Decision5","Decision3","Decision")) {
            score_rows <- scores_data[Winner == winner & Loser == loser & Outcome == alt]
            if (nrow(score_rows) > 0) break
          }
        }
        if (nrow(score_rows) == 0)
          score_rows <- scores_data[Winner == winner & Loser == loser]
        if (nrow(score_rows) == 0) next
        
        sr <- score_rows[1]
        
        plan_list[[plan_idx]] <- list(
          FightIdx = fi,
          Fighter1 = f1,
          Fighter2 = f2,
          Winner   = winner,
          Loser    = loser,
          Outcome  = oc,
          SimStart = fight_sim_counter,
          SimEnd   = fight_sim_counter + n_oc - 1L,
          N        = n_oc,
          Dec5     = is_5r,
          W_DK_P5 = sr$Winner_DK_Base_P5,  W_DK_P10 = sr$Winner_DK_Base_P10,
          W_DK_P25= sr$Winner_DK_Base_P25, W_DK_P50 = sr$Winner_DK_Base_P50,
          W_DK_P75= sr$Winner_DK_Base_P75, W_DK_P90 = sr$Winner_DK_Base_P90,
          W_DK_P95= sr$Winner_DK_Base_P95,
          W_FD_P5 = sr$Winner_FD_Base_P5,  W_FD_P10 = sr$Winner_FD_Base_P10,
          W_FD_P25= sr$Winner_FD_Base_P25, W_FD_P50 = sr$Winner_FD_Base_P50,
          W_FD_P75= sr$Winner_FD_Base_P75, W_FD_P90 = sr$Winner_FD_Base_P90,
          W_FD_P95= sr$Winner_FD_Base_P95,
          L_DK_P5 = sr$Loser_DK_Base_P5,   L_DK_P10 = sr$Loser_DK_Base_P10,
          L_DK_P25= sr$Loser_DK_Base_P25,  L_DK_P50 = sr$Loser_DK_Base_P50,
          L_DK_P75= sr$Loser_DK_Base_P75,  L_DK_P90 = sr$Loser_DK_Base_P90,
          L_DK_P95= sr$Loser_DK_Base_P95,
          L_FD_P5 = sr$Loser_FD_Base_P5,   L_FD_P10 = sr$Loser_FD_Base_P10,
          L_FD_P25= sr$Loser_FD_Base_P25,  L_FD_P50 = sr$Loser_FD_Base_P50,
          L_FD_P75= sr$Loser_FD_Base_P75,  L_FD_P90 = sr$Loser_FD_Base_P90,
          L_FD_P95= sr$Loser_FD_Base_P95
        )
        
        fight_sim_counter <- fight_sim_counter + n_oc
        plan_idx <- plan_idx + 1L
      }
    }
  }
  
  plan <- rbindlist(plan_list[1:(plan_idx - 1L)], fill = TRUE)
  
  cb("Generating scores...", 0.35)
  
  result_list <- vector("list", nrow(plan) * 2L)
  result_idx  <- 1L
  
  for (ri in seq_len(nrow(plan))) {
    row    <- plan[ri]
    n_oc   <- row$N
    sim_ids <- row$SimStart:row$SimEnd
    oc      <- row$Outcome
    vis_oc  <- categorize_outcome(oc)
    
    dk_bonus <- get_win_bonus(oc, "DK")
    fd_bonus <- get_win_bonus(oc, "FD")
    
    w_dk <- sample_scores_vectorized(row$W_DK_P5, row$W_DK_P10, row$W_DK_P25,
                                     row$W_DK_P50, row$W_DK_P75, row$W_DK_P90,
                                     row$W_DK_P95, n_oc) + dk_bonus
    w_fd <- sample_scores_vectorized(row$W_FD_P5, row$W_FD_P10, row$W_FD_P25,
                                     row$W_FD_P50, row$W_FD_P75, row$W_FD_P90,
                                     row$W_FD_P95, n_oc) + fd_bonus
    l_dk <- sample_scores_vectorized(row$L_DK_P5, row$L_DK_P10, row$L_DK_P25,
                                     row$L_DK_P50, row$L_DK_P75, row$L_DK_P90,
                                     row$L_DK_P95, n_oc)
    l_fd <- sample_scores_vectorized(row$L_FD_P5, row$L_FD_P10, row$L_FD_P25,
                                     row$L_FD_P50, row$L_FD_P75, row$L_FD_P90,
                                     row$L_FD_P95, n_oc)
    
    if (!isFALSE(getOption("gts.mma_wl_corr"))) {
      rho_key <- if (oc == "Decision") (if (isTRUE(row$Dec5)) "Decision5" else "Decision3") else oc
      rho <- if (isTRUE(row$Dec5) && rho_key %in% names(MMA_WL_RHO5)) unname(MMA_WL_RHO5[rho_key]) else unname(MMA_WL_RHO[rho_key])
      if (length(rho) == 1L && !is.na(rho)) {
        lr <- wl_reorder(w_dk, list(l_dk, l_fd), rho)
        l_dk <- lr[[1]]; l_fd <- lr[[2]]
      }
    }
    result_list[[result_idx]] <- data.table(
      SimID    = sim_ids, Player = row$Winner,
      DKScore  = w_dk,    FDScore = w_fd,
      Win      = 1L,      Outcome = vis_oc, FightIdx = row$FightIdx
    )
    result_idx <- result_idx + 1L
    
    result_list[[result_idx]] <- data.table(
      SimID    = sim_ids, Player = row$Loser,
      DKScore  = l_dk,    FDScore = l_fd,
      Win      = 0L,      Outcome = vis_oc, FightIdx = row$FightIdx
    )
    result_idx <- result_idx + 1L
    
    
  }
  sim_results <- rbindlist(result_list[1:(result_idx - 1L)], use.names = TRUE)
  
  # Assign shared SimIDs 1..n_sims across all fights so each SimID = one full slate.
  # Winner and loser of each fight are a paired set — they share the same SimID and
  # must stay together (you can't have both fighters get a winner score in the same sim).
  # We shuffle at the SimID level: randomly reassign which slot (1..n_sims) each
  # existing SimID maps to, keeping winner+loser pairs intact.
  # Since fights are independent, any random pairing across fights is valid.
  sim_results_list <- vector("list", n_fights)
  for (fi in seq_len(n_fights)) {
    block <- sim_results[FightIdx == fi]
    
    # Existing SimIDs for this fight (1..~n_sims, may have ±1 from rounding)
    existing_ids <- sort(unique(block$SimID))
    n_existing   <- length(existing_ids)
    
    # Trim to exactly n_sims: drop extras, or resample to fill gaps
    if (n_existing > n_sims) {
      keep_ids   <- existing_ids[1:n_sims]
      block      <- block[SimID %in% keep_ids]
      existing_ids <- keep_ids
    } else if (n_existing < n_sims) {
      # Duplicate a few sims to reach n_sims (the ±1 rounding edge case).
      #
      # This used to copy random ROWS while KEEPING their SimID, which was wrong twice
      # over (fixed 25 Sep 2026): the copies collided with the rows they came from, so a
      # fighter had two rows in one sim, and because the copies reused existing ids the
      # block still covered only n_existing distinct sims. A single duplicated
      # Player x SimID is not a small error downstream -- dcast() without fun.aggregate
      # silently switches the WHOLE matrix to counts, so every score becomes a 1 or a 2
      # (mma_engine's win matrix, and the Cash Game tab's median scores). Picking random
      # rows could also copy a winner without his paired loser.
      #
      # Copy whole sims instead -- both fighters of the pair -- onto fresh, unused ids.
      need    <- n_sims - n_existing
      src_ids <- sample(existing_ids, need, replace = TRUE)
      new_ids <- max(existing_ids) + seq_len(need)
      extra   <- rbindlist(lapply(seq_len(need), function(j) {
        r <- block[SimID == src_ids[j]]
        r[, SimID := new_ids[j]]
        r
      }))
      block      <- rbind(block, extra)
      existing_ids <- sort(unique(block$SimID))
    }
    
    # Random permutation: each old SimID → a new slot in 1..n_sims
    # Winner and loser share the same old SimID, so they both move to the same new slot
    perm <- sample(n_sims)                          # new slot for each old id position
    id_map <- setNames(perm, as.character(existing_ids[1:n_sims]))
    block[, SimID := id_map[as.character(SimID)]]
    
    sim_results_list[[fi]] <- block
  }
  sim_results <- rbindlist(sim_results_list)
  sim_results[, FightIdx := NULL]
  
  
  
  cb("Building results...", 0.82)
  
  metadata <- create_mma_metadata(fights_data)
  
  # Fantasy projection stats
  build_fantasy_stats <- function(score_col, sal_col, own_col, ppd_denom = 1000) {
    stats <- sim_results[, .(
      TotalFights  = .N,
      Wins         = sum(Win == 1L),
      Median_Score = median(get(score_col), na.rm = TRUE),
      Avg_Score    = mean(get(score_col),   na.rm = TRUE),
      Win_Median   = median(get(score_col)[Win == 1L], na.rm = TRUE)
    ), by = Player]
    stats[, WinRate := Wins / TotalFights]
    sal_tbl <- metadata[, .(Player, Salary = get(sal_col), Own = get(own_col), WinProb)]
    stats   <- merge(stats, sal_tbl, by = "Player", all.x = TRUE)
    stats[, PPD := Median_Score / (Salary / ppd_denom)]
    stats[, c("TotalFights","Wins") := NULL]
    setorder(stats, -Median_Score)
    stats
  }
  
  dk_fantasy <- if ("DKSalary" %in% names(metadata) && !all(is.na(metadata$DKSalary))) {
    build_fantasy_stats("DKScore", "DKSalary", "DKOwn", 1000)
  } else { NULL }
  fd_fantasy <- if ("FDSalary" %in% names(metadata) && !all(is.na(metadata$FDSalary))) {
    build_fantasy_stats("FDScore", "FDSalary", "FDOwn", 1)
  } else { NULL }
  # Showdown: DK scoring with SD salary and ownership (showdown slates only)
  sd_fantasy <- if ("SDOwn" %in% names(metadata) && !all(is.na(metadata$SDOwn))) {
    build_fantasy_stats("DKScore", "SDSalary", "SDOwn", 1000)
  } else {
    NULL
  }
  
  # Outcome distribution for stacked bar
  total_per_fighter <- sim_results[, .(TotalFights = .N), by = Player]
  outcome_pct <- sim_results[Win == 1L, .(Count = .N), by = .(Player, Outcome)]
  outcome_pct <- merge(outcome_pct, total_per_fighter, by = "Player")
  outcome_pct[, WinPct := Count / TotalFights * 100]
  
  sal_cols_avail <- intersect(c("Player","DKSalary","FDSalary","SDSalary"), names(metadata))
  fighter_summary <- merge(
    sim_results[, .(WinRate = mean(Win == 1L) * 100), by = Player],
    metadata[, ..sal_cols_avail],
    by = "Player", all.x = TRUE
  )
  # Sort by whichever salary is available: SD first, then DK
  sort_sal <- if ("SDSalary" %in% names(fighter_summary)) "SDSalary"
  else if ("DKSalary" %in% names(fighter_summary)) "DKSalary" else NULL
  if (!is.null(sort_sal)) setorderv(fighter_summary, sort_sal)
  # Labels built per-platform in the app renderer (platform not known here)
  # outcome_pct YLabel also set in app renderer
  
  score_dist <- sim_results[, .(Player, DKScore, FDScore, Win)]
  
  # Fight-level combined scores: both fighters summed per sim per fight
  # Uses fight_pairs and metadata opponent lookup already built above
  fight_scores <- sim_results[, .(
    CombinedDK = sum(DKScore),
    CombinedFD = sum(FDScore),
    Outcome    = Outcome[Win == 1L][1],
    Winner     = Player[Win == 1L][1]
  ), by = .(SimID, FightIdx = {
    # Map player back to fight index via opponent lookup
    opp_lu <- unique(fights_data[, .(Name, Opponent)])
    fi_lu  <- data.table(
      Player   = fight_pairs$Fighter1,
      FightIdx = seq_len(n_fights)
    )
    fi_lu2 <- data.table(
      Player   = fight_pairs$Fighter2,
      FightIdx = seq_len(n_fights)
    )
    all_fi <- rbind(fi_lu, fi_lu2)
    all_fi[match(sim_results$Player, all_fi$Player), FightIdx]
  })]
  
  # Simpler approach: build fight_scores directly from plan
  fight_scores <- rbindlist(lapply(seq_len(n_fights), function(fi) {
    f1 <- fight_pairs$Fighter1[fi]
    f2 <- fight_pairs$Fighter2[fi]
    fight_label <- paste0(f1, " vs ", f2)
    block <- sim_results[Player %in% c(f1, f2)]
    if (nrow(block) == 0) return(NULL)
    block[, .(
      FightLabel  = fight_label,
      CombinedDK  = sum(DKScore),
      CombinedFD  = sum(FDScore),
      Outcome     = Outcome[Win == 1L][1] %||% Outcome[1],
      Winner      = Player[Win == 1L][1]  %||% Player[1]
    ), by = SimID]
  }))
  
  sport_visuals <- list(
    dk_fantasy      = dk_fantasy,
    fd_fantasy      = fd_fantasy,
    sd_fantasy      = sd_fantasy,
    outcome_pct     = outcome_pct,
    fighter_summary = fighter_summary,
    score_dist      = score_dist,
    fight_scores    = fight_scores,
    player_data     = metadata
  )
  
  elapsed <- round((proc.time()["elapsed"] - t_start)[1], 1)
  cat(sprintf("  MMA sim complete: %d fighters | %s rows | %.1fs\n",
              nrow(metadata), format(nrow(sim_results), big.mark=","), elapsed))
  cb("Complete", 1.0)
  
  # Signal which platforms are present so app can hide unavailable buttons
  has_fd <- !all(is.na(metadata$FDSalary))
  has_sd <- !all(is.na(metadata$SDSalary))
  
  return(list(
    sim_results   = sim_results,
    metadata      = metadata,
    sport_visuals = sport_visuals,
    has_fd        = has_fd,
    has_sd        = has_sd
  ))
}

# ============================================================================
# LINEUP METRICS - EXPECTED WINS (post-optimization, mirrors Tennis)
# ============================================================================

calculate_mma_lineup_metrics <- function(scored_lineups, sim_results, metadata) {
  library(data.table)
  setDT(sim_results); setDT(scored_lineups)
  
  if (!"Win" %in% names(sim_results)) {
    warning("Win column not found - skipping MMA lineup metrics")
    return(scored_lineups)
  }
  
  # Detect player columns based on lineup mode:
  #   standard -> Player1..Player6
  #   mvp      -> MVP, Player1..Player5
  #   captain  -> Captain, Util1..Util5
  if ("Captain" %in% names(scored_lineups)) {
    player_cols <- c("Captain", grep("^Util", names(scored_lineups), value = TRUE))
  } else if ("MVP" %in% names(scored_lineups)) {
    player_cols <- c("MVP", grep("^Player", names(scored_lineups), value = TRUE))
  } else {
    player_cols <- grep("^Player", names(scored_lineups), value = TRUE)
  }
  roster_size <- length(player_cols)
  
  # Build win lookup: player -> simID -> win (1/0)
  # Use a simple named vector per sim approach via long-format join
  # win_by_player_sim: keyed by Player + SimID for fast lookup
  win_lookup <- sim_results[, .(Player, SimID, Win)]
  setkey(win_lookup, Player, SimID)
  
  all_sims    <- sort(unique(sim_results$SimID))
  n_sims      <- length(all_sims)
  all_players <- unique(sim_results$Player)
  
  # Wide matrix: rows=Player (alphabetical after dcast), cols=SimID
  # fun.aggregate is NOT optional. Without it, ONE duplicated Player x SimID makes dcast
  # aggregate with length() -- for EVERY cell, not just the duplicate -- so the win flags
  # silently become row counts. Win is a 0/1 flag and any duplicate is an identical copy,
  # so max() is the identity here. OptimalLineups_Core.R guards its own dcasts the same
  # way ("multiple rows per player per sim in some configurations").
  win_wide <- dcast(win_lookup, Player ~ SimID, value.var = "Win",
                    fun.aggregate = max, fill = 0L)
  sim_id_cols <- as.character(all_sims)
  # Ensure column order matches all_sims
  sim_id_cols <- intersect(sim_id_cols, names(win_wide))
  
  # Player -> row index lookup for fast matrix subsetting
  player_row <- setNames(seq_len(nrow(win_wide)), win_wide$Player)
  win_mat    <- as.matrix(win_wide[, ..sim_id_cols])  # n_players x n_sims
  
  # For each lineup: look up each fighter's win row, sum per sim, compute metrics
  n_lineups <- nrow(scored_lineups)
  total_ew      <- numeric(n_lineups)
  win_all_pct   <- numeric(n_lineups)
  win_5plus_pct <- numeric(n_lineups)
  
  for (i in seq_len(n_lineups)) {
    fighters     <- as.character(unlist(scored_lineups[i, ..player_cols]))
    row_idx      <- player_row[fighters]
    row_idx      <- row_idx[!is.na(row_idx)]
    if (length(row_idx) == 0) next
    wins_per_sim  <- colSums(win_mat[row_idx, , drop = FALSE])
    total_ew[i]      <- round(mean(wins_per_sim), 2)
    win_all_pct[i]   <- round(mean(wins_per_sim >= roster_size) * 100, 1)
    win_5plus_pct[i] <- round(mean(wins_per_sim >= (roster_size - 1L)) * 100, 1)
  }
  
  scored_lineups[, TotalEW     := total_ew]
  scored_lineups[, Win6Pct     := win_all_pct]
  scored_lineups[, Win5PlusPct := win_5plus_pct]
  
  return(scored_lineups)
}