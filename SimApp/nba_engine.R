# ============================================================================
# NBA SIMULATION ENGINE — Golden Ticket Sims
# ============================================================================
# Stat model: Negative Binomial draws per player per stat, normalized to
# sim-row team totals. fg3_rate drawn from Beta(alpha,beta) per player per sim.
# See InputMaker_NBA.R for parameter estimation details.
# ============================================================================

library(data.table); library(readxl); library(lpSolve)

# ── INPUT READER ──────────────────────────────────────────────────────────────

# ── GAME-SCRIPT TABLES (22 Oct 2026) ─────────────────────────────────────────
# Optional sheets of an old-format NBA workbook, written by NBA/R/old_engine_workbook.R:
#   Params        key / value rows: script_minutes (1 = on), pool_tilt, rho_<role>, sig_k_<role>, version ...
#   Script_Shifts role (starter / bench15 / bench<15), margin_class (<10, 10-19, 20+), ot (0/1), shift (minutes vs the projection)
# A workbook without both sheets behaves exactly as before.
nba_read_script <- function(file_path) {
  pr <- as.data.table(read_excel(file_path, sheet = "Params"))[, 1:2]; setnames(pr, c("name", "value"))
  kv <- setNames(as.list(pr[[2]]), trimws(as.character(pr[[1]]))); num <- function(k, d = NA_real_) { v <- suppressWarnings(as.numeric(kv[[k]])); if (!length(v) || is.na(v)) d else v }
  sh <- as.data.table(read_excel(file_path, sheet = "Script_Shifts")); setnames(sh, trimws(names(sh)))
  roles <- c("starter", "bench15", "bench<15"); mcls <- c("<10", "10-19", "20+")
  shift_mat <- setNames(lapply(roles, function(r) { m <- matrix(0, 3, 2); for (i in 1:3) for (o in 0:1) { v <- sh[role == r & margin_class == mcls[i] & as.integer(ot) == o, shift]; if (length(v) && !is.na(v[1])) m[i, o + 1] <- v[1] }; m }), roles)
  rho <- setNames(lapply(roles, function(r) num(paste0("rho_", r), 0)), roles); sig_k <- setNames(lapply(roles, function(r) num(paste0("sig_k_", r), 1)), roles)
  list(on = isTRUE(num("script_minutes", 0) == 1), shift_mat = shift_mat, rho = rho, sig_k = sig_k, version = as.character(kv[["version"]]),
       ftm_phi = { v <- num("ftm_phi_scale", 1); if (is.finite(v) && v > 0) v else 1 }, ast_draw = isTRUE(num("ast_draw", 0) == 1), sig_scale = { v <- num("minutes_sigma_scale", 1); if (is.finite(v) && v > 0) v else 1 },
       pace_stretch = { v <- num("pace_stretch", 1); if (is.finite(v) && v > 0) v else 1 }, exit_p = { v <- num("exit_p", 0); if (is.finite(v) && v > 0 && v < 1) v else 0 })
}

read_nba_input <- function(file_path) {
  sheets <- excel_sheets(file_path)
  if ("Profiles" %in% sheets) return(read_nba_input_v2(file_path, sheets))   # v2 workbook (18 Oct 2026)
  
  # IDs and Games tabs are optional -- SD-only input files omit them.
  # When absent, slate and game context are derived from team tabs + sim sheet names.
  sim_names <- grep("^Sim_",sheets,value=TRUE)
  if (!length(sim_names)) stop("No Sim_ sheets found.")
  sim_games <- setNames(lapply(sim_names,function(s) as.data.table(read_excel(file_path,sheet=s))),
                        sub("^Sim_","",sim_names))
  
  sd_names <- grep("^SD\\d+_IDs$",sheets,value=TRUE)
  sd_ids <- if (length(sd_names)) setNames(lapply(sd_names,function(s){
    dt<-as.data.table(read_excel(file_path,sheet=s)); setnames(dt,trimws(names(dt))); dt
  }), sub("_IDs$","",sd_names)) else list()
  
  fixed_sheets <- c("IDs","Games","Params","Script_Shifts","Tilt_Info",sd_names,sim_names,grep("^H2H_",sheets,value=TRUE))
  team_sheet_names <- setdiff(sheets, fixed_sheets)
  if (!length(team_sheet_names)) stop("No team tabs found.")
  team_data <- setNames(lapply(team_sheet_names,function(s){
    dt<-as.data.table(read_excel(file_path,sheet=s)); setnames(dt,trimws(names(dt)))
    drop<-intersect(c("DKSal","FDSal","RGProj","RGFDProj"),names(dt))
    if (length(drop)) dt[,(drop):=NULL]; dt
  }), team_sheet_names)
  
  games <- as.data.table(read_excel(file_path, sheet="Games"))
  setnames(games, trimws(names(games)))
  games[, SimKey := paste0(HomeTeam,"_vs_",AwayTeam)]
  team_game_lu <- rbind(
    games[, .(Team=HomeTeam,SimKey,GameKey,GameTime,GameRank,OverUnder,HomeSpread,ShowdownFile)],
    games[, .(Team=AwayTeam,SimKey,GameKey,GameTime,GameRank,OverUnder,HomeSpread,ShowdownFile)]
  )
  ids   <- as.data.table(read_excel(file_path, sheet="IDs"))
  setnames(ids, trimws(names(ids))); setnames(ids, "Name", "Player")
  slate <- merge(ids, team_game_lu, by="Team", all.x=TRUE)
  
  slate <- unique(slate, by="Player")
  script <- NULL
  if (all(c("Params","Script_Shifts") %in% sheets)) script <- tryCatch(nba_read_script(file_path), error=function(e){ cat("  (game-script tables unreadable, script minutes off:",conditionMessage(e),")\n"); NULL })
  cat(sprintf("NBA Input: %d players | %d games | %d team tabs | %d sim sheets%s\n",
              nrow(slate),nrow(games),length(team_data),length(sim_games),
              if (!is.null(script) && isTRUE(script$on)) " | game-script minutes ON" else ""))
  list(slate=slate,sim_games=sim_games,team_data=team_data,games=games,sd_ids=sd_ids,script=script)
}

# ── SCORING ───────────────────────────────────────────────────────────────────

dk_score_nba <- function(pts,tpm,reb,ast,stl,blk,to) {
  base <- pts+tpm*0.5+reb*1.25+ast*1.5+stl*2+blk*2-to*0.5
  cats <- (pts>=10)+(reb>=10)+(ast>=10)+(blk>=10)+(stl>=10)
  base+ifelse(cats>=3,3.0,ifelse(cats>=2,1.5,0.0))
}
fd_score_nba <- function(pts,fgm,tpm,reb,ast,stl,blk,to)
  pts+fgm*2+tpm+reb*1.2+ast*1.5+stl*3+blk*3-to

# ── NEGBIN DRAW ───────────────────────────────────────────────────────────────
# NegBin(size=phi, mu=mu): mean=mu, var=mu+mu^2/phi
draw_negbin <- function(mu,phi,n) as.integer(rnbinom(n,size=max(phi,0.5),mu=max(mu,0)))

# ── MAIN SIMULATION ───────────────────────────────────────────────────────────

run_nba_simulation <- function(input_data, n_sims=10000, config=NULL, progress_callback=NULL) {
  if (!is.null(input_data$v2)) return(run_nba_simulation_v2(input_data, n_sims, config, progress_callback))
  
  slate<-input_data$slate; sim_games<-input_data$sim_games; team_data<-input_data$team_data
  cb<-function(d,v){if(!is.null(progress_callback))progress_callback(d,v)
    cat(sprintf("  [%.0f%%] %s\n",v*100,d));flush.console()}
  start_time<-proc.time(); team_abbrevs<-unique(slate$Team)
  record_on<-isTRUE(config$record_extras) || isTRUE(getOption("gts_sim_record"))   # extra per-sim outputs for the sim record (22 Oct 2026); off = nothing extra is computed
  ASSIST_RATE_3PM<-0.80; ASSIST_RATE_2PM<-0.49
  share_stats<-c("fgm","ftm","reb","ast","stl","blk","to")
  sim_col<-c(fgm="fgm",ftm="ftm",reb="reb",ast="ast",stl="stl",blk="blk",to="to")
  mu_cols <-c(fgm="fgm_mu_pm",ftm="ftm_mu_pm",reb="reb_mu_pm",ast="ast_mu_pm",
              stl="stl_mu_pm",blk="blk_mu_pm",to="to_mu_pm")
  phi_cols<-c(fgm="fgm_phi",  ftm="ftm_phi",  reb="reb_phi",  ast="ast_phi",
              stl="stl_phi",  blk="blk_phi",  to="to_phi")
  for (ta in team_abbrevs) if (!ta %in% names(team_data)) stop(sprintf("No team tab: %s",ta))
  
  # ── Player list ──
  cb("Building player roster...",0.03)
  # Cols from IDs tab only -- DKSalary/FDSalary/DKPos/FDPos/DKOwn/FDOwn/DKProj/FDProj/Mins
  # now live in the team tab and come through via team_data merge below
  slate_cols<-c("Player","DKID","FDID",
                "GameKey","SimKey","GameTime","GameRank","OverUnder","HomeSpread","Team")
  player_list<-rbindlist(lapply(team_abbrevs,function(team){
    tab<-team_data[[team]]; sl<-slate[Team==team,intersect(slate_cols,names(slate)),with=FALSE]
    m<-tab[Name %in% sl$Player]; if(!nrow(m)) return(NULL)
    merged<-merge(m,sl,by.x="Name",by.y="Player",all.x=TRUE)
    needed<-c("DKSalary","FDSalary","DKPos","FDPos","DKOwn","FDOwn",
              "DKProj","FDProj","Mins","mins_sigma",
              "fg3_mean","fg3_alpha","fg3_beta",
              "pot_ast_share","ast_conv",unname(mu_cols),unname(phi_cols))
    for(col in needed) if(!col %in% names(merged)) merged[,(col):=NA_real_]
    merged[,Team:=team]; merged
  }),fill=TRUE)
  if (!nrow(player_list)) stop("No players matched.")
  n_players<-nrow(player_list); player_names<-player_list$Name; player_teams<-player_list$Team
  cat(sprintf("  Active players: %d\n",n_players))
  
  # ── Sim sheets & row sampling ──
  game_keys<-unique(player_list$SimKey)
  game_sim_dt<-setNames(lapply(game_keys,function(gk){
    if(gk %in% names(sim_games)) return(sim_games[[gk]])
    parts<-strsplit(gk,"_vs_")[[1]]; rk<-paste0(parts[2],"_vs_",parts[1])
    if(rk %in% names(sim_games)) return(sim_games[[rk]])
    stop(sprintf("No Sim_ sheet: %s",gk))
  }),game_keys)
  cb("Sampling game rows...",0.06)
  game_row_idx<-setNames(lapply(game_keys,function(gk)
    sample.int(nrow(game_sim_dt[[gk]]),n_sims,replace=TRUE)),game_keys)
  
  # ── Per-team prep ──
  cb("Prepping team data...",0.08)
  team_data_prepped<-setNames(lapply(team_abbrevs,function(team){
    pidx<-which(player_teams==team); n_team<-length(pidx)
    gk<-player_list[pidx[1],SimKey]; dt<-game_sim_dt[[gk]]; ri<-game_row_idx[[gk]]
    totals<-setNames(lapply(share_stats,function(s){
      col<-paste0(team,"_",sim_col[s])
      if(!col %in% names(dt)) stop(sprintf("Sim sheet missing: %s",col))
      as.numeric(dt[[col]])[ri]
    }),share_stats)
    tpm_cn<-paste0(team,"_tpm")
    totals[["tpm_sim"]]<-if(tpm_cn %in% names(dt)) as.numeric(dt[[tpm_cn]])[ri] else rep(0,n_sims)
    # Game-total stretch (23 Oct 2026): every team stat total t -> m + k (t - m), m = the (tilted) mean over sims, so the mean stays on the market and the sd of the team total scales by k. The sampled game row is
    # shared by both teams and all stats, so this is one shared pace / total factor. Workbook Params pace_stretch = k (absent or 1 = off); options(nba_total_stretch = k) overrides (test / rollback: 1).
    k_st<-if(!is.null(getOption("nba_total_stretch"))) getOption("nba_total_stretch") else if(!is.null(input_data$script)) input_data$script$pace_stretch else 1
    if (is.finite(k_st) && k_st>0 && k_st!=1) for (nm_ in names(totals)) { v_<-totals[[nm_]]; m_<-mean(v_); totals[[nm_]]<-pmax(m_+k_st*(v_-m_),0) }
    # Minutes: truncated Normal draws renormed to team total of 240
    pm_proj<-as.numeric(player_list$Mins[pidx])
    mins_avg_fb<-if("minutes_avg" %in% names(player_list)) as.numeric(player_list$minutes_avg[pidx]) else rep(NA_real_,length(pidx))
    pm_proj<-ifelse(is.na(pm_proj)|pm_proj<=0,ifelse(is.na(mins_avg_fb)|mins_avg_fb<=0,24,mins_avg_fb),pm_proj)
    pm_sigma<-if("mins_sigma" %in% names(player_list)) as.numeric(player_list$mins_sigma[pidx]) else rep(3.0,length(pidx))
    pm_sigma[is.na(pm_sigma)|pm_sigma<=0]<-3.0
    if (!is.null(input_data$script) && is.finite(input_data$script$sig_scale) && input_data$script$sig_scale != 1) pm_sigma<-pm_sigma*input_data$script$sig_scale   # workbook Params minutes_sigma_scale (22 Oct 2026)
    # ---- Game-script minutes (22 Oct 2026). ON only when the workbook carries Params (script_minutes = 1) + Script_Shifts and the Sim_ rows carry `ot`; otherwise the original code below runs unchanged.
    # One script per sim for the team: margin class (<10, 10-19, 20+) and OT periods come from the sampled historical game row, so every player on the team shares them. Minutes = projection
    # + shift[role, margin class, OT] + noise (player sigma x script-free scale, shared team factor rho). Team total = 240 + 25*OT; only non-starters are rescaled to it, so the starter shift is kept.
    script_tab<-input_data$script
    script_on<-!is.null(script_tab) && isTRUE(script_tab$on) && ("ot" %in% names(dt)) && !isFALSE(getOption("nba_script_on"))
    ot_s<-NULL; margin_s<-NULL; mcl_s<-NULL
    if (script_on || record_on) {
      pts_self_s<-paste0(team,"_pts"); gkp_s<-strsplit(gk,"_vs_")[[1]]; opp_s<-if(gkp_s[1]==team) gkp_s[2] else gkp_s[1]
      if (pts_self_s %in% names(dt) && paste0(opp_s,"_pts") %in% names(dt)) {
        margin_s<-abs(as.numeric(dt[[pts_self_s]])[ri]-as.numeric(dt[[paste0(opp_s,"_pts")]])[ri]); mcl_s<-as.integer(cut(margin_s,c(-1,9,19,99),labels=FALSE)) }
      ot_s<-if("ot" %in% names(dt)) as.integer(dt[["ot"]])[ri] else rep(0L,n_sims); ot_s[is.na(ot_s)]<-0L
    }
    if (script_on && !is.null(mcl_s)) {
      rk_s<-rank(-pm_proj,ties.method="first"); role_s<-ifelse(rk_s<=5,"starter",ifelse(pm_proj>=15,"bench15","bench<15"))
      shv<-function(r){ m<-script_tab$shift_mat[[r]]; m[cbind(mcl_s,(ot_s>0)+1L)] }
      zt<-rnorm(n_sims); mins_mat<-matrix(0.0,n_team,n_sims)
      for(pi in seq_len(n_team)){ r<-role_s[pi]; rr<-script_tab$rho[[r]]; sig<-pm_sigma[pi]*script_tab$sig_k[[r]]
        mins_mat[pi,]<-pm_proj[pi]+shv(r)+sig*(sqrt(rr)*zt+sqrt(1-rr)*rnorm(n_sims)) }
      mins_mat<-pmax(pmin(mins_mat,48),0)
      # Mid-game exit (23 Oct 2026): a player projected 20+ min leaves in a fraction p of sims (injury / ejection) and plays r x projection, r ~ 0.5 x Beta(2.3, 1) (median about 0.37; 2018-26 box scores: a rotation
      # player plays under half his expected minutes about 2% of games). The rest of the team is rescaled to the team total below. Workbook Params exit_p (absent or 0 = off); options(nba_exit_p = p) overrides.
      ex_p<-if(!is.null(getOption("nba_exit_p"))) getOption("nba_exit_p") else if(!is.null(input_data$script)) input_data$script$exit_p else 0
      if (is.finite(ex_p) && ex_p>0) for (pi in which(pm_proj>=20)) { hit<-runif(n_sims)<ex_p; if (any(hit)) mins_mat[pi,hit]<-pm_proj[pi]*0.5*rbeta(sum(hit),2.3,1) }
      tgt_s<-240+25*ot_s; is_st<-role_s=="starter"
      if(any(is_st) && any(!is_st)){ Ss<-colSums(mins_mat[is_st,,drop=FALSE]); Sb<-colSums(mins_mat[!is_st,,drop=FALSE]); kb<-pmin(pmax((tgt_s-Ss)/pmax(Sb,1e-6),0.4),2.5); mins_mat[!is_st,]<-sweep(mins_mat[!is_st,,drop=FALSE],2,kb,`*`) }
      team_mins_sum<-colSums(mins_mat); team_mins_sum[team_mins_sum<=0]<-240
      mins_mat<-sweep(mins_mat,2,tgt_s/team_mins_sum,`*`)
    } else {
    mins_mat<-matrix(0.0,n_team,n_sims)
    for(pi in seq_len(n_team)){
      raw_d<-rnorm(n_sims,mean=pm_proj[pi],sd=pm_sigma[pi])
      mins_mat[pi,]<-pmax(pmin(raw_d,48),0)
    }
    # Game-script minutes adjustment ------------------------------------
    # Close games: starters play more, bench less
    # Blowouts: starters rest earlier, bench gets run
    pts_col_self <- paste0(team, "_pts")
    gk_parts <- strsplit(gk, "_vs_")[[1]]
    opp_team <- if (gk_parts[1] == team) gk_parts[2] else gk_parts[1]
    pts_col_opp <- paste0(opp_team, "_pts")
    if (pts_col_self %in% names(dt) && pts_col_opp %in% names(dt)) {
      self_pts <- as.numeric(dt[[pts_col_self]])[ri]
      opp_pts  <- as.numeric(dt[[pts_col_opp]])[ri]
      margin   <- abs(self_pts - opp_pts)
      # game_script: +0.15 at margin=0 (tight), 0 at ~10, -0.15 at 25+
      game_script <- pmin(pmax((10 - margin) / 60, -0.15), 0.15)
      mean_proj <- mean(pm_proj)
      for (pi in seq_len(n_team)) {
        role_factor <- (pm_proj[pi] - mean_proj) / pmax(mean_proj, 1)
        mins_mat[pi,] <- mins_mat[pi,] * (1 + game_script * role_factor)
      }
      mins_mat <- pmax(mins_mat, 0)
    }
    team_mins_sum<-colSums(mins_mat)
    team_mins_sum[team_mins_sum<=0]<-240
    mins_mat<-sweep(mins_mat,2,240/team_mins_sum,`*`)
    }
    # NegBin param matrices
    mu_mat <-matrix(0.0,n_team,length(share_stats),dimnames=list(NULL,share_stats))
    phi_mat<-matrix(4.0,n_team,length(share_stats),dimnames=list(NULL,share_stats))
    for(j in seq_along(share_stats)){
      s<-share_stats[j]
      mu_v<-if(mu_cols[s] %in% names(player_list)){v<-as.numeric(player_list[[mu_cols[s]]][pidx]);v[is.na(v)]<-0;v} else rep(0,n_team)
      phi_v<-if(phi_cols[s] %in% names(player_list)){v<-as.numeric(player_list[[phi_cols[s]]][pidx]);v[is.na(v)]<-4;v} else rep(4,n_team)
      mu_mat[,j]<-mu_v; phi_mat[,j]<-phi_v
      # free-throw dispersion (22 Oct 2026): workbook Params ftm_phi_scale multiplies the free-throw NegBin phi (below 1 = wider lines). Only when the key is present; options(nba_ftm_phi_scale=<x>) overrides (test / rollback: 1).
      if (s=="ftm") { fp_<-if(!is.null(getOption("nba_ftm_phi_scale"))) getOption("nba_ftm_phi_scale") else if(!is.null(input_data$script)) input_data$script$ftm_phi else 1; if (is.finite(fp_) && fp_>0 && fp_!=1) phi_mat[,j]<-phi_mat[,j]*fp_ }
    }
    fg3_alpha<-as.numeric(player_list$fg3_alpha[pidx]); fg3_alpha[is.na(fg3_alpha)]<-0.9
    fg3_beta <-as.numeric(player_list$fg3_beta[pidx]);  fg3_beta[is.na(fg3_beta)]<-2.1
    pas<-as.numeric(player_list$pot_ast_share[pidx]); pas[is.na(pas)]<-1/n_team
    acv<-as.numeric(player_list$ast_conv[pidx]);       acv[is.na(acv)]<-0.35
    aw_raw<-pas*acv; aw_sum<-sum(aw_raw,na.rm=TRUE)
    aw<-if(aw_sum>0) aw_raw/aw_sum else rep(1/n_team,n_team)
    list(pidx=pidx,n_team=n_team,totals=totals,mu_mat=mu_mat,phi_mat=phi_mat,
         mins_mat=mins_mat,fg3_alpha=fg3_alpha,fg3_beta=fg3_beta,ast_weight=aw,
         ot_s=ot_s,mcl_s=mcl_s,margin_s=margin_s,gk=gk)
  }),team_abbrevs)
  
  # ── NegBin draws + team-total normalization ──
  # For each stat: draw NegBin(mu_i, phi_i) per player, then normalize to
  # sim-row team total. NegBin gives correct tail width; normalization anchors
  # to the game environment. Together they replace the old empirical-percentile
  # interp_shares() approach that compressed variance.
  cb("Drawing stats (NegBin)...",0.15)
  stat_mats<-setNames(lapply(share_stats,function(s) matrix(0L,n_players,n_sims)),share_stats)
  tpm_mat<-matrix(0L,n_players,n_sims)
  
  normalize_to_total <- function(raw_mat, team_tot, mu_vec, n_team) {
    col_sums<-colSums(raw_mat)
    zero_sims<-which(col_sums==0)
    if(length(zero_sims)){
      mu_sum<-sum(mu_vec); shares<-if(mu_sum>0) mu_vec/mu_sum else rep(1/n_team,n_team)
      for(zs in zero_sims){raw_mat[,zs]<-as.integer(round(shares*team_tot[zs]));col_sums[zs]<-max(sum(raw_mat[,zs]),1)}
    }
    scaled <-sweep(raw_mat,2,team_tot/col_sums,`*`)
    floored<-matrix(as.integer(floor(scaled)),n_team,n_sims)
    resid  <-as.integer(round(team_tot))-colSums(floored)
    frac   <-scaled-floored
    for(si in seq_len(n_sims)){
      r<-resid[si]; if(r==0||!is.finite(r)) next
      if(r>0){
        top<-order(frac[,si],decreasing=TRUE)[seq_len(min(r,n_team))]
        floored[top,si]<-floored[top,si]+1L
      } else {
        elig<-which(floored[,si]>0); if(!length(elig)) next
        ord<-elig[order(frac[elig,si])]; sub_n<-seq_len(min(abs(r),length(ord)))
        floored[ord[sub_n],si]<-floored[ord[sub_n],si]-1L
      }
    }
    floored
  }
  
  for(team in team_abbrevs){
    td<-team_data_prepped[[team]]; pidx<-td$pidx
    for(j in seq_along(share_stats)){
      s<-share_stats[j]; mu_vec<-td$mu_mat[,j]; phi_vec<-td$phi_mat[,j]; team_tot<-td$totals[[s]]
      raw_mat<-matrix(0L,td$n_team,n_sims)
      for(pi in seq_len(td$n_team)){
        mu_sims<-pmax(mu_vec[pi]*td$mins_mat[pi,]/36,0)
        raw_mat[pi,]<-as.integer(rnbinom(n_sims,size=max(phi_vec[pi],0.5),mu=mu_sims))
      }
      stat_mats[[s]][pidx,]<-normalize_to_total(raw_mat,team_tot,mu_vec,td$n_team)
    }
  }
  
  # ── Beta fg3_rate -> tpm derivation ──
  # Beta(alpha,beta) per player per sim. Bounded [0,1] by construction.
  # Captures real shot-mix variability (some nights all 2s, some nights all 3s).
  # Normalized to sim-row team tpm. Hard constraint: tpm <= fgm.
  cb("Deriving 3-pointers (Beta fg3_rate)...",0.55)
  for(team in team_abbrevs){
    td<-team_data_prepped[[team]]; pidx<-td$pidx; n_t<-td$n_team
    fgm_t<-stat_mats[["fgm"]][pidx,,drop=FALSE]; sim_tpm<-td$totals[["tpm_sim"]]
    fg3_mat<-matrix(0.0,n_t,n_sims)
    for(pi in seq_len(n_t)) fg3_mat[pi,]<-rbeta(n_sims,max(td$fg3_alpha[pi],0.1),max(td$fg3_beta[pi],0.1))
    tpm_nat<-fgm_t*fg3_mat; nat_sum<-colSums(tpm_nat); nat_sum[nat_sum==0]<-1
    tpm_sc <-sweep(tpm_nat,2,sim_tpm/nat_sum,`*`)
    tpm_rnd<-pmin(matrix(as.integer(round(tpm_sc)),n_t,n_sims),fgm_t)
    tpm_frac<-tpm_sc-floor(tpm_sc); tgt<-as.integer(round(sim_tpm))
    for(s in seq_len(n_sims)){
      diff<-tgt[s]-sum(tpm_rnd[,s])
      if(diff==0||all(fgm_t[,s]==0)) next
      if(diff>0){
        elig<-which(tpm_rnd[,s]<fgm_t[,s]); if(!length(elig)) next
        ord<-elig[order(tpm_frac[elig,s],decreasing=TRUE)]; add<-seq_len(min(diff,length(ord)))
        tpm_rnd[ord[add],s]<-tpm_rnd[ord[add],s]+1L
      } else {
        elig<-which(tpm_rnd[,s]>0); if(!length(elig)) next
        ord<-elig[order(tpm_frac[elig,s])]; sub_n<-seq_len(min(abs(diff),length(ord)))
        tpm_rnd[ord[sub_n],s]<-tpm_rnd[ord[sub_n],s]-1L
      }
    }
    tpm_mat[pidx,]<-tpm_rnd
  }
  
  # ── pts ──
  pts_mat<-2L*stat_mats[["fgm"]]+tpm_mat+stat_mats[["ftm"]]
  
  # ── Assist reallocation (scorer != assister) ──
  cb("Assigning assists...",0.75)
  for(team in team_abbrevs){
    td<-team_data_prepped[[team]]; pidx<-td$pidx; n_t<-td$n_team
    fgm_t<-stat_mats[["fgm"]][pidx,,drop=FALSE]; tpm_t<-tpm_mat[pidx,,drop=FALSE]
    twom_t<-pmax(fgm_t-tpm_t,0L); ast_t<-stat_mats[["ast"]][pidx,,drop=FALSE]
    assistable<-round(tpm_t*ASSIST_RATE_3PM+twom_t*ASSIST_RATE_2PM)
    team_ast<-colSums(ast_t); working_ast<-pmin(team_ast,colSums(assistable))
    working_ast[is.na(working_ast)]<-0L
    scale<-ifelse(!is.na(team_ast)&team_ast>0,working_ast/team_ast,1); scale[is.na(scale)]<-1
    ast_sc<-sweep(ast_t,2,scale,`*`)
    ast_fl<-matrix(as.integer(floor(ast_sc)),n_t,n_sims)
    resid <-working_ast-colSums(ast_fl); resid[is.na(resid)]<-0L; frac<-ast_sc-ast_fl
    for(s in seq_len(n_sims)){r<-as.integer(resid[s]);if(!is.na(r)&&r>0L){
      top<-order(frac[,s],decreasing=TRUE)[seq_len(r)]; ast_fl[top,s]<-ast_fl[top,s]+1L}}
    aw<-td$ast_weight; new_ast<-matrix(0L,n_t,n_sims)
    for(i in seq_len(n_t)){
      bi<-assistable[i,]; if(all(bi==0)) next
      w<-matrix(aw,n_t,n_sims); w[i,]<-0; csw<-colSums(w); zc<-csw==0
      if(any(zc)){w[,zc]<-1/(n_t-1L);w[i,zc]<-0;csw[zc]<-1}
      w<-sweep(w,2,csw,`/`); cr<-sweep(w,2,bi,`*`); cf<-matrix(as.integer(floor(cr)),n_t,n_sims)
      cfs<-cr-cf; cresid<-bi-colSums(cf); cresid[is.na(cresid)]<-0L
      for(s in seq_len(n_sims)){r<-as.integer(cresid[s]);if(!is.na(r)&&r>0L){
        elig<-setdiff(order(cfs[,s],decreasing=TRUE),i); top<-elig[seq_len(min(r,length(elig)))]
        cf[top,s]<-cf[top,s]+1L}}
      new_ast<-new_ast+cf
    }
    if (!is.null(input_data$script) && isTRUE(input_data$script$ast_draw) && !isFALSE(getOption("nba_ast_draw"))) {
      # Per-player assist dispersion (22 Oct 2026, workbook Params ast_draw = 1). The deterministic split above (floor of assist weight x assistable baskets) left a player's assists varying only with the team total
      # (simulated sd about 0.6 vs 1.5-2 real; sd ratio 3.4 on finished slates). Each player keeps his own NegBin draw (ast_fl, scaled to the capped team assists with largest remainder) and the own-basket rule becomes a cap: a player
      # cannot assist more baskets than his teammates score (team assistable minus his own); any excess moves to teammates with room.
      cap<-sweep(-assistable,2,colSums(assistable),`+`); cap[cap<0]<-0L
      over<-pmax(ast_fl-cap,0L); ast_fl<-ast_fl-over
      for(s_ in which(colSums(over)>0)){ ex<-sum(over[,s_]); while(ex>0){ room<-cap[,s_]-ast_fl[,s_]; ok<-which(room>0); if(!length(ok)) break
          j<-ok[which.max(room[ok]*aw[ok]+runif(length(ok))*1e-6)]; ast_fl[j,s_]<-ast_fl[j,s_]+1L; ex<-ex-1L } }
      new_ast<-matrix(as.integer(ast_fl),n_t,n_sims)
    }
    stat_mats[["ast"]][pidx,]<-new_ast
  }
  
  # ── Score ──
  cb("Scoring...",0.90)
  dk_mat<-dk_score_nba(pts_mat,tpm_mat,stat_mats[["reb"]],stat_mats[["ast"]],stat_mats[["stl"]],stat_mats[["blk"]],stat_mats[["to"]])
  fd_mat<-fd_score_nba(pts_mat,stat_mats[["fgm"]],tpm_mat,stat_mats[["reb"]],stat_mats[["ast"]],stat_mats[["stl"]],stat_mats[["blk"]],stat_mats[["to"]])
  
  # ── Assemble ──
  cb("Assembling results...",0.93)
  sim_results<-data.table(SimID=rep(seq_len(n_sims),each=n_players),
                          Player=rep(player_names,times=n_sims),
                          DKScore=as.vector(dk_mat),FDScore=as.vector(fd_mat))
  for(s in share_stats) sim_results[[s]]<-as.integer(as.vector(stat_mats[[s]]))
  sim_results[["tpm"]] <-as.integer(as.vector(tpm_mat))
  sim_results[["pts"]] <-as.integer(as.vector(pts_mat))
  sim_results[["twom"]]<-as.integer(as.vector(pmax(stat_mats[["fgm"]]-tpm_mat,0L)))
  
  # ── Metadata ──
  cb("Building metadata...",0.96)
  keep_cols<-intersect(c("Name","DKID","FDID","DKSalary","FDSalary","DKPos","FDPos",
                         "DKOwn","FDOwn","Team","GameKey","SimKey","GameTime","GameRank",
                         "OverUnder","HomeSpread","DKProj","FDProj","Mins",
                         "CPTSalary","CPTOwn","CPTProj"),names(player_list))
  metadata<-unique(player_list[,..keep_cols],by="Name"); setnames(metadata,"Name","Player")
  metadata[,GameTimeSort:=as.numeric(as.POSIXct(paste(Sys.Date(),GameTime),
                                                format="%Y-%m-%d %I:%M %p",tz="America/New_York"))]
  
  if(length(input_data$sd_ids)){
    game_sd_lu<-unique(rbind(input_data$games[,.(Team=HomeTeam,ShowdownFile)],
                             input_data$games[,.(Team=AwayTeam,ShowdownFile)]))
    metadata<-merge(metadata,game_sd_lu,by="Team",all.x=TRUE)
    sd_all<-rbindlist(lapply(names(input_data$sd_ids),function(n){dt<-copy(input_data$sd_ids[[n]]);dt[,SDFile:=n];dt}),fill=TRUE)
    setnames(sd_all,"Name","Player"); sd_all[,Player:=trimws(iconv(Player,to="ASCII//TRANSLIT"))]
    sd_sub<-sd_all[,.(Player,Team,SDFile,CPTID=CPT_ID,CPTSalary=as.numeric(CPT_Salary),
                      SDID=as.character(UTIL_ID),SDSalary=as.numeric(UTIL_Salary))]
    if(!"ShowdownFile" %in% names(metadata)) metadata[,ShowdownFile:=NA_character_]
    missing_sf<-is.na(metadata$ShowdownFile)
    if(any(missing_sf)){lu_vec<-setNames(game_sd_lu$ShowdownFile,game_sd_lu$Team);metadata[missing_sf,ShowdownFile:=lu_vec[Team]]}
    # Drop any SD columns already in metadata (from team tab passthrough)
    # so the sd_sub values from the SD_IDs tab win cleanly
    sd_cols <- c("CPTID","CPTSalary","SDID","SDSalary")
    metadata[, (intersect(sd_cols, names(metadata))) := NULL]
    metadata<-merge(metadata,sd_sub,by.x=c("Player","Team","ShowdownFile"),by.y=c("Player","Team","SDFile"),all.x=TRUE)
  }
  sim_results<-sim_results[Player %in% metadata$Player]
  has_fd<-"FDSalary" %in% names(metadata)&&any(!is.na(metadata$FDSalary)&metadata$FDSalary>0)
  has_sd<-"CPTSalary" %in% names(metadata)&&any(!is.na(metadata$CPTSalary)&metadata$CPTSalary>0)
  elapsed<-round((proc.time()-start_time)["elapsed"],1)
  cat(sprintf("  NBA sim complete: %d sims | %d players | %.1fs\n",n_sims,nrow(metadata),elapsed))
  
  # ── Visuals ──
  cb("Building visuals...",0.98)
  teams<-sort(unique(metadata$Team)); twom_v<-pmax(stat_mats[["fgm"]]-tpm_mat,0L)
  pos_lu<-unique(player_list[,.(Player=Name,
                                DKPos=if("DKPos" %in% names(player_list)) DKPos else NA_character_,
                                FDPos=if("FDPos" %in% names(player_list)) FDPos else NA_character_)])
  player_means<-data.table(Player=player_names,Team=player_teams,
                           DKAvgFP=round(rowMeans(dk_mat),1),FDAvgFP=round(rowMeans(fd_mat),1),AvgFP=round(rowMeans(dk_mat),1),
                           pts=round(rowMeans(pts_mat),1),tpm=round(rowMeans(tpm_mat),1),twom=round(rowMeans(twom_v),1),
                           ftm=round(rowMeans(stat_mats[["ftm"]]),1),reb=round(rowMeans(stat_mats[["reb"]]),1),
                           ast=round(rowMeans(stat_mats[["ast"]]),1),stl=round(rowMeans(stat_mats[["stl"]]),1),
                           blk=round(rowMeans(stat_mats[["blk"]]),1),to=round(rowMeans(stat_mats[["to"]]),1))
  player_means<-merge(player_means,pos_lu,by="Player",all.x=TRUE)
  setorder(player_means,Team,-DKAvgFP)
  team_means<-rbindlist(lapply(teams,function(tm){
    idx<-which(player_teams==tm)
    data.table(Team=tm,
               DKAvgFP=round(mean(colSums(dk_mat[idx,,drop=FALSE])),1),
               FDAvgFP=round(mean(colSums(fd_mat[idx,,drop=FALSE])),1),
               AvgFP  =round(mean(colSums(dk_mat[idx,,drop=FALSE])),1),
               pts=round(mean(colSums(pts_mat[idx,,drop=FALSE])),1),
               tpm=round(mean(colSums(tpm_mat[idx,,drop=FALSE])),1),
               twom=round(mean(colSums(twom_v[idx,,drop=FALSE])),1),
               ftm=round(mean(colSums(stat_mats[["ftm"]][idx,,drop=FALSE])),1),
               reb=round(mean(colSums(stat_mats[["reb"]][idx,,drop=FALSE])),1),
               ast=round(mean(colSums(stat_mats[["ast"]][idx,,drop=FALSE])),1),
               stl=round(mean(colSums(stat_mats[["stl"]][idx,,drop=FALSE])),1),
               blk=round(mean(colSums(stat_mats[["blk"]][idx,,drop=FALSE])),1),
               to =round(mean(colSums(stat_mats[["to"]] [idx,,drop=FALSE])),1))
  })); setorder(team_means,-DKAvgFP)
  sport_visuals<-list(teams=teams,player_means=player_means,team_means=team_means)
  res<-list(sim_results=sim_results,metadata=metadata,has_fd=has_fd,has_sd=has_sd,sport_visuals=sport_visuals)
  if (record_on) {
    # Extra per-sim outputs for the sim record (22 Oct 2026). Only built when the record flag is on. Usage and possessions are makes-based proxies (the engine draws makes, not attempts):
    # usage_proxy = (FGM + 0.44*FTM + TOV) share of the team; poss_proxy = team FGM + 0.44*FTM + TOV.
    cats<-(pts_mat>=10L)+(stat_mats[["reb"]]>=10L)+(stat_mats[["ast"]]>=10L)+(stat_mats[["stl"]]>=10L)+(stat_mats[["blk"]]>=10L)
    pmin_l<-vector("list",length(team_abbrevs)); tg_l<-vector("list",length(team_abbrevs)); usg<-numeric(n_players)
    for (ti in seq_along(team_abbrevs)) { td<-team_data_prepped[[ti]]; pidx<-td$pidx; mm<-td$mins_mat
      qs<-t(apply(mm,1,quantile,probs=c(.05,.25,.5,.75,.95)))
      pmin_l[[ti]]<-data.table(Player=player_names[pidx],Team=team_abbrevs[ti],min_mean=rowMeans(mm),min_sd=apply(mm,1,sd),min_p05=qs[,1],min_p25=qs[,2],min_p50=qs[,3],min_p75=qs[,4],min_p95=qs[,5])
      uu<-stat_mats[["fgm"]][pidx,,drop=FALSE]+0.44*stat_mats[["ftm"]][pidx,,drop=FALSE]+stat_mats[["to"]][pidx,,drop=FALSE]; tu<-colSums(uu); tu[tu==0]<-1; usg[pidx]<-rowMeans(sweep(uu,2,tu,`/`))
      tot<-colSums(mm); ot<-if(is.null(td$ot_s)) rep(0L,n_sims) else td$ot_s; mc<-td$mcl_s
      tg_l[[ti]]<-data.table(Team=team_abbrevs[ti],SimKey=td$gk,min_total_mean=mean(tot),min_total_sd=sd(tot),ot_rate=mean(ot>0),ot2_rate=mean(ot>1),
        margin_lt10=if(is.null(mc)) NA_real_ else mean(mc==1L),margin_10_19=if(is.null(mc)) NA_real_ else mean(mc==2L),margin_20plus=if(is.null(mc)) NA_real_ else mean(mc==3L),
        margin_mean=if(is.null(td$margin_s)) NA_real_ else mean(td$margin_s),poss_proxy_mean=mean(colSums(uu)),poss_proxy_sd=sd(colSums(uu))) }
    pm<-rbindlist(pmin_l); pm[,usage_proxy:=usg[match(paste(Player,Team),paste(player_names,player_teams))]]
    pm[,`:=`(dd_rate=rowMeans(cats>=2L)[match(paste(Player,Team),paste(player_names,player_teams))],td_rate=rowMeans(cats>=3L)[match(paste(Player,Team),paste(player_names,player_teams))])]
    res$record<-list(player_minutes=pm,team_game=rbindlist(tg_l),script=list(on=if(is.null(input_data$script)) FALSE else isTRUE(input_data$script$on),version=if(is.null(input_data$script)) NA_character_ else input_data$script$version),n_sims=n_sims)
  }
  res
}

# ============================================================================
# NBA SLOT ASSIGNMENT
# DK: PG/SG/SF/PF/C/G/F/UTIL   FD: PG/PG/SG/SG/SF/SF/PF/PF/C
# ============================================================================

assign_nba_slots_dk <- function(cm) {
  setorder(cm, game_rank, Player)
  slots <- list(PG=NA_character_,SG=NA_character_,SF=NA_character_,PF=NA_character_,
                C=NA_character_,G=NA_character_,F=NA_character_,UTIL=NA_character_)
  fill_slot <- function(player, pos) {
    cands <- character(0)
    if (grepl("PG",pos))        cands <- c(cands,"PG")
    if (grepl("SG",pos))        cands <- c(cands,"SG")
    if (grepl("SF",pos))        cands <- c(cands,"SF")
    if (grepl("PF",pos))        cands <- c(cands,"PF")
    if (grepl("^C$|C/|/C",pos)) cands <- c(cands,"C")
    if (grepl("PG|SG",pos))     cands <- c(cands,"G")
    if (grepl("SF|PF",pos))     cands <- c(cands,"F")
    cands <- c(unique(cands),"UTIL")
    for (sl in cands) if (sl %in% names(slots)&&is.na(slots[[sl]])){slots[[sl]]<<-player;return(TRUE)}
    FALSE
  }
  for (idx in seq_len(nrow(cm)))
    if (!fill_slot(cm$Player[idx],cm$DKPos[idx])) return(NULL)
  if (any(sapply(slots,is.na))) return(NULL)
  slots
}

assign_nba_slots_fd <- function(cm) {
  setorder(cm, game_rank, Player)
  slots <- list(PG1=NA_character_,PG2=NA_character_,SG1=NA_character_,SG2=NA_character_,
                SF1=NA_character_,SF2=NA_character_,PF1=NA_character_,PF2=NA_character_,C=NA_character_)
  fill_slot <- function(player, pos) {
    cands <- character(0)
    if (grepl("PG",pos))        cands <- c(cands,"PG1","PG2")
    if (grepl("SG",pos))        cands <- c(cands,"SG1","SG2")
    if (grepl("SF",pos))        cands <- c(cands,"SF1","SF2")
    if (grepl("PF",pos))        cands <- c(cands,"PF1","PF2")
    if (grepl("^C$|C/|/C",pos)) cands <- c(cands,"C")
    cands <- unique(cands)
    for (sl in cands) if (sl %in% names(slots)&&is.na(slots[[sl]])){slots[[sl]]<<-player;return(TRUE)}
    FALSE
  }
  for (idx in seq_len(nrow(cm)))
    if (!fill_slot(cm$Player[idx],cm$FDPos[idx])) return(NULL)
  if (any(sapply(slots,is.na))) return(NULL)
  slots
}


# ============================================================================
# NBA DK CLASSIC OPTIMIZER
# 8 players: PG/SG/SF/PF/C/G/F/UTIL  $50K  >=2G >=2F >=1C  <=7 from one game
# ============================================================================

# Phase 1 worker: exact optimal DK lineup for each sim in `od` (a slice of opt_data). Pure function of its inputs, no RNG.
nba_p1_chunk <- function(od, salary_cap) {
  suppressMessages({ library(data.table); library(lpSolve) })
  setkey(od, SimID); ids <- unique(od$SimID); out <- vector("list", length(ids))
  for (i in seq_along(ids)) {
    pool<-od[.(ids[i])]; n_p<-nrow(pool); if(n_p<8L) next
    gkp<-unique(pool$GameKey)
    gc<-if(length(gkp)>=2L) lapply(gkp,function(gk) as.integer(pool$GameKey==gk)) else list()
    n_gc<-length(gc)
    f_con<-rbind(rep(1L,n_p),pool$Salary,as.integer(pool$g_elig),as.integer(pool$f_elig),
                 as.integer(pool$c_elig),if(n_gc) do.call(rbind,gc) else matrix(nrow=0,ncol=n_p))
    sol<-tryCatch(lp("max",pool$FantasyPoints,f_con,c("==","<=",">=",">=",">=",rep("<=",n_gc)),
                     c(8L,salary_cap,2L,2L,1L,rep(7L,n_gc)),all.bin=TRUE)$solution,error=function(e)NULL)
    if (is.null(sol)||sum(sol)<8L) next
    chosen<-pool[sol==1]; sig<-paste(sort(chosen$Player),collapse="|")
    out[[i]]<-data.table(Lineup=sig,TotalSalary=sum(chosen$Salary),TotalScore=sum(chosen$FantasyPoints))
  }
  out
}

# Splits the sims into contiguous blocks over PSOCK workers (GTS_MAX_WORKERS cap through .opt_workers). Results come back in sim
# order, so the lineup table equals the serial loop's. Serial with one worker or few sims. 21 Oct 2026.
nba_p1_solve <- function(opt_data, sim_ids, salary_cap, verbose = TRUE) {
  n_sims <- length(sim_ids)
  nw <- if (exists(".opt_workers", mode = "function")) .opt_workers() else 1L
  nw <- max(1L, min(nw, ceiling(n_sims / 500)))
  if (nw < 2L) return(nba_p1_chunk(opt_data, salary_cap))
  if (verbose) cat(sprintf("  Using %d workers\n", nw))
  blocks <- split(sim_ids, cut(seq_along(sim_ids), nw, labels = FALSE))
  parts <- lapply(blocks, function(b) opt_data[.(b)])
  fn <- nba_p1_chunk; environment(fn) <- globalenv()
  cl <- parallel::makeCluster(nw, type = "PSOCK"); on.exit(parallel::stopCluster(cl), add = TRUE)
  res <- parallel::clusterApply(cl, parts, fn, salary_cap = salary_cap)
  unlist(res, recursive = FALSE, use.names = FALSE)
}

find_optimal_lineups_nba <- function(sim_results, metadata, config, verbose=TRUE) {
  if (verbose) cat("\nPhase 1: NBA DK lineups (per-sim LP)...\n")
  setDT(sim_results); setDT(metadata)
  salary_cap  <- config$salary_cap
  max_lineups <- if (!is.null(config$max_lineups)) config$max_lineups else 5000L
  meta <- unique(metadata[,.(Player,DKSalary,DKPos,GameKey)],by="Player")
  meta[,g_elig:=grepl("PG|SG",DKPos)][,f_elig:=grepl("SF|PF",DKPos)]
  meta[,c_elig:=grepl("^C$|C/|/C",DKPos)]
  if ("GameRank" %in% names(metadata)){
    meta<-merge(meta,unique(metadata[,.(Player,GameRank)]),by="Player",all.x=TRUE)
    meta[,game_rank:=GameRank][is.na(game_rank),game_rank:=1L][,GameRank:=NULL]
  } else meta[,game_rank:=1L]
  if (!"GameKey" %in% names(meta)) meta[,GameKey:="G1"]
  meta[is.na(GameKey),GameKey:="G1"]
  opt_data<-merge(sim_results[,.(SimID,Player,FantasyPoints=DKScore)],
                  meta[,.(Player,Salary=DKSalary,g_elig,f_elig,c_elig,game_rank,GameKey)],by="Player")
  opt_data<-opt_data[Salary>0&!is.na(Salary)&!is.na(FantasyPoints)]
  setkey(opt_data,SimID)
  sim_ids<-unique(opt_data$SimID); n_sims<-length(sim_ids)
  start_t<-Sys.time(); prog_freq<-max(1L,n_sims%/%20L)
  if (verbose) cat(sprintf("  %d players | %s sims | $%s cap\n",nrow(meta),
                           format(n_sims,big.mark=","),format(salary_cap,big.mark=",")))
  lineup_list <- nba_p1_solve(opt_data, sim_ids, salary_cap, verbose = verbose)
  if(verbose) cat("\n")
  valid<-lineup_list[!sapply(lineup_list,is.null)]; if(!length(valid)) stop("No valid NBA DK lineups")
  all_dt<-rbindlist(valid)
  counts<-all_dt[,.(Top1Count=.N,TotalSalary=TotalSalary[1],AvgScore=mean(TotalScore)),by=Lineup]
  counts[,rand:=runif(.N)]; setorder(counts,-Top1Count,rand); counts[,rand:=NULL]
  slot_list<-vector("list",nrow(counts)); n_ok<-0L   # stops once max_lineups lineups are legal: same first max_lineups, same order
  cm_cols<-intersect(c("Player","DKPos","game_rank"),names(meta))
  for(li in seq_len(nrow(counts))){
    players<-strsplit(counts$Lineup[li],"\\|")[[1]]
    cm<-meta[Player %in% players,..cm_cols]; slots<-assign_nba_slots_dk(cm)
    if(!is.null(slots)){ slot_list[[li]]<-as.data.table(c(list(Lineup=counts$Lineup[li]),slots)); n_ok<-n_ok+1L; if(n_ok>=max_lineups) break }
  }
  slot_dt<-rbindlist(slot_list[!sapply(slot_list,is.null)])
  counts<-merge(counts,slot_dt,by="Lineup",all.x=TRUE)
  unique_lineups<-counts[!is.na(PG),.(TotalSalary,Top1Count,AvgScore,
                                      Player1=PG,Player2=SG,Player3=SF,Player4=PF,Player5=C,Player6=G,Player7=F,Player8=UTIL)]
  if(nrow(unique_lineups)>max_lineups) unique_lineups<-unique_lineups[1:max_lineups]
  elapsed<-as.numeric(difftime(Sys.time(),start_t,units="secs"))
  if(verbose) cat(sprintf("  \u2713 %s DK lineups | %.1fs\n",format(nrow(unique_lineups),big.mark=","),elapsed))
  list(unique_lineups=unique_lineups,n_sims=n_sims,config=config,mode="nba_dk")
}


# ============================================================================
# NBA FD CLASSIC OPTIMIZER
# 9 players: PG/PG/SG/SG/SF/SF/PF/PF/C  $60K  >=2 each pos >=1C
# ============================================================================

find_optimal_lineups_nba_fd <- function(sim_results, metadata, config, verbose=TRUE) {
  if(verbose) cat("\nPhase 1: NBA FD lineups (per-sim LP)...\n")
  setDT(sim_results); setDT(metadata)
  salary_cap<-config$salary_cap; max_lineups<-if(!is.null(config$max_lineups)) config$max_lineups else 5000L
  meta<-unique(metadata[!is.na(FDSalary)&FDSalary>0,.(Player,FDSalary,FDPos,GameKey)],by="Player")
  if("GameRank" %in% names(metadata)){
    meta<-merge(meta,unique(metadata[,.(Player,GameRank)]),by="Player",all.x=TRUE)
    meta[,game_rank:=GameRank][is.na(game_rank),game_rank:=1L][,GameRank:=NULL]
  } else meta[,game_rank:=1L]
  meta[,pg_elig:=grepl("PG",FDPos)][,sg_elig:=grepl("SG",FDPos)]
  meta[,sf_elig:=grepl("SF",FDPos)][,pf_elig:=grepl("PF",FDPos)]
  meta[,c_elig:=grepl("^C$|C/|/C",FDPos)]
  opt_data<-merge(sim_results[,.(SimID,Player,FantasyPoints=FDScore)],
                  meta[,.(Player,Salary=FDSalary,pg_elig,sg_elig,sf_elig,pf_elig,c_elig,game_rank,FDPos,GameKey)],by="Player")
  opt_data<-opt_data[Salary>0&!is.na(Salary)&!is.na(FantasyPoints)]
  setkey(opt_data,SimID)
  sim_ids<-unique(opt_data$SimID); n_sims<-length(sim_ids)
  start_t<-Sys.time(); prog_freq<-max(1L,n_sims%/%20L); lineup_list<-vector("list",n_sims)
  for(i in seq_along(sim_ids)){
    sid<-sim_ids[i]; pool<-opt_data[.(sid)]; if(nrow(pool)<9L) next
    f_con<-rbind(rep(1L,nrow(pool)),pool$Salary,as.integer(pool$pg_elig),as.integer(pool$sg_elig),
                 as.integer(pool$sf_elig),as.integer(pool$pf_elig),as.integer(pool$c_elig))
    sol<-tryCatch(lp("max",pool$FantasyPoints,f_con,c("==","<=",">=",">=",">=",">=",">="),
                     c(9L,salary_cap,2L,2L,2L,2L,1L),all.bin=TRUE)$solution,error=function(e)NULL)
    if(is.null(sol)||sum(sol)<9L) next
    chosen<-pool[sol==1]; sig<-paste(sort(chosen$Player),collapse="|")
    lineup_list[[i]]<-data.table(Lineup=sig,TotalSalary=sum(chosen$Salary),TotalScore=sum(chosen$FantasyPoints))
    if(verbose&&i%%prog_freq==0L){cat(sprintf("\r  Phase 1: %d%% | %.1fs",round(i/n_sims*100),
                                              as.numeric(difftime(Sys.time(),start_t,units="secs"))));flush.console()}
  }
  if(verbose) cat("\n")
  valid<-lineup_list[!sapply(lineup_list,is.null)]; if(!length(valid)) stop("No valid NBA FD lineups")
  all_dt<-rbindlist(valid)
  counts<-all_dt[,.(Top1Count=.N,TotalSalary=TotalSalary[1],AvgScore=mean(TotalScore)),by=Lineup]
  counts[,rand:=runif(.N)]; setorder(counts,-Top1Count,rand); counts[,rand:=NULL]
  slot_list<-vector("list",nrow(counts))
  for(li in seq_len(nrow(counts))){
    players<-strsplit(counts$Lineup[li],"\\|")[[1]]
    cm_cols<-intersect(c("Player","FDPos","game_rank"),names(meta))
    cm<-meta[Player %in% players,..cm_cols]; slots<-assign_nba_slots_fd(cm)
    if(!is.null(slots)) slot_list[[li]]<-as.data.table(c(list(Lineup=counts$Lineup[li]),slots))
  }
  slot_dt<-rbindlist(slot_list[!sapply(slot_list,is.null)])
  counts<-merge(counts,slot_dt,by="Lineup",all.x=TRUE)
  unique_lineups<-counts[!is.na(PG1),.(TotalSalary,Top1Count,AvgScore,
                                       Player1=PG1,Player2=PG2,Player3=SG1,Player4=SG2,
                                       Player5=SF1,Player6=SF2,Player7=PF1,Player8=PF2,Player9=C)]
  if(nrow(unique_lineups)>max_lineups) unique_lineups<-unique_lineups[1:max_lineups]
  elapsed<-as.numeric(difftime(Sys.time(),start_t,units="secs"))
  if(verbose) cat(sprintf("  \u2713 %s FD lineups | %.1fs\n",format(nrow(unique_lineups),big.mark=","),elapsed))
  list(unique_lineups=unique_lineups,n_sims=n_sims,config=config,mode="nba_fd")
}


# ============================================================================
# NBA SHOWDOWN OPTIMIZER
# CPT x1.5 + 5 FLEX  $50K  both teams required
# ============================================================================

find_optimal_lineups_nba_sd <- function(sim_results, metadata, config, verbose=TRUE) {
  if(verbose) cat("\nPhase 1: NBA Showdown lineups (per-sim greedy)...\n")
  setDT(sim_results); setDT(metadata)
  salary_cap<-config$salary_cap; max_lineups<-if(!is.null(config$max_lineups)) config$max_lineups else 5000L
  cpt_mult<-1.5
  meta<-unique(metadata[!is.na(CPTSalary)&CPTSalary>0&!is.na(SDSalary)&SDSalary>0,
                        .(Player,Team,CPTSalary,SDSalary,GameKey)],by="Player")
  if(!nrow(meta)) stop("No SD-eligible players.")
  if(length(unique(meta$Team))<2) warning("NBA SD: fewer than 2 teams.")
  opt_data<-merge(sim_results[,.(SimID,Player,DKScore)],meta[,.(Player,Team,CPTSalary,SDSalary)],by="Player")
  opt_data<-opt_data[!is.na(DKScore)]; setkey(opt_data,SimID)
  sim_ids<-unique(opt_data$SimID); n_sims<-length(sim_ids)
  start_t<-Sys.time(); prog_freq<-max(1L,n_sims%/%20L); lineup_list<-vector("list",n_sims)
  for(i in seq_along(sim_ids)){
    sid<-sim_ids[i]; sd<-opt_data[.(sid)]; setorder(sd,-DKScore)
    best_score<- -Inf; best_lineup<-NULL
    for(ci in seq_len(nrow(sd))){
      cpt_player<-sd$Player[ci]; cpt_sal<-sd$CPTSalary[ci]
      cpt_score<-sd$DKScore[ci]*cpt_mult; if(cpt_sal>salary_cap) next
      rem_cap<-salary_cap-cpt_sal; flex<-sd[Player!=cpt_player]; setorder(flex,-DKScore)
      picked_f<-character(5L); n_picked<-0L; sal_used<-0; flex_score<-0
      for(j in seq_len(nrow(flex))){
        if(n_picked==5L) break
        if(sal_used+flex$SDSalary[j]<=rem_cap){
          n_picked<-n_picked+1L; picked_f[n_picked]<-flex$Player[j]
          sal_used<-sal_used+flex$SDSalary[j]; flex_score<-flex_score+flex$DKScore[j]
        }
      }
      if(n_picked==5L){
        all_p<-c(cpt_player,picked_f[1:5]); lteams<-sd$Team[match(all_p,sd$Player)]
        if(length(unique(lteams))<2L) next
        total<-cpt_score+flex_score
        if(total>best_score){best_score<-total
        best_lineup<-list(Captain=cpt_player,Flex=sort(picked_f),
                          TotalSalary=cpt_sal+sal_used,TotalScore=total)}
      }
    }
    if(!is.null(best_lineup)){
      lineup_list[[i]]<-data.table(
        Lineup=paste(c(best_lineup$Captain,best_lineup$Flex),collapse="|"),
        TotalSalary=best_lineup$TotalSalary,TotalScore=best_lineup$TotalScore,
        Captain=best_lineup$Captain,Util1=best_lineup$Flex[1],Util2=best_lineup$Flex[2],
        Util3=best_lineup$Flex[3],Util4=best_lineup$Flex[4],Util5=best_lineup$Flex[5])
    }
    if(verbose&&i%%prog_freq==0L){cat(sprintf("\r  Phase 1: %d%% | %.1fs",round(i/n_sims*100),
                                              as.numeric(difftime(Sys.time(),start_t,units="secs"))));flush.console()}
  }
  if(verbose) cat("\n")
  valid<-lineup_list[!sapply(lineup_list,is.null)]; if(!length(valid)) stop("No valid NBA SD lineups")
  all_dt<-rbindlist(valid)
  counts<-all_dt[,.(Top1Count=.N,TotalSalary=TotalSalary[1],AvgScore=mean(TotalScore),
                    Captain=Captain[1],Util1=Util1[1],Util2=Util2[1],Util3=Util3[1],
                    Util4=Util4[1],Util5=Util5[1]),by=Lineup]
  counts[,rand:=runif(.N)]; setorder(counts,-Top1Count,rand); counts[,rand:=NULL]
  if(nrow(counts)>max_lineups) counts<-counts[1:max_lineups]
  unique_lineups<-counts[,.(TotalSalary,Top1Count,AvgScore,Captain,Util1,Util2,Util3,Util4,Util5)]
  elapsed<-as.numeric(difftime(Sys.time(),start_t,units="secs"))
  if(verbose) cat(sprintf("  \u2713 %s SD lineups | %.1fs\n",format(nrow(unique_lineups),big.mark=","),elapsed))
  list(unique_lineups=unique_lineups,n_sims=n_sims,config=config,mode="captain")
}


# ============================================================================
# LINEUP METRICS PLACEHOLDER
# ============================================================================

calculate_nba_lineup_metrics <- function(scored_lineups, sim_results, metadata) {
  scored_lineups
}

# ============================================================================
# NBA ENGINE v2 (18 Oct 2026) -- bootstrap of the player's own recent games
# ============================================================================
# Workbook layout (one sheet per day, every subset runs off it):
#   Players   Name, Team, Opp, GameKey, DKID, FDID, DKSalary, FDSalary, DKPos, FDPos, DKOwn, FDOwn,
#             Mins (the outside source's minutes: the ONLY outside number the sim uses), ETRProj (a check, never read here)
#   Games     GameKey, HomeTeam, AwayTeam, GameTime, GameRank, OverUnder, HomeSpread, ShowdownFile
#   Profiles  Name, Team, w (recency weight), min, pts, tpm, fgm, ftm, reb, ast, stl, blk, tov   (one row per past game)
#   MinPool   bucket, lo, hi, ratio   (real actual/expected minutes ratios, by expected-minutes bucket)
#   Params    param, value              (sigma_rate)
#   SDn_IDs   as v1 (Name, Team, CPT_ID, CPT_Salary, UTIL_ID, UTIL_Salary)
# One draw per player per sim: a past game picked by weight gives the per-minute stat line (rate scenario); the minutes
# scenario is Mins x a ratio from MinPool; the line is scaled to those minutes, each stat rounded to an integer and
# scored. A lognormal factor (sigma_rate) covers how well the true rate is known. Out of sample (2025-26) the 10-90%
# band held 80.2% of results (NBA/review/v2proto.R, v2tune.R). Players are drawn independently.

read_nba_input_v2 <- function(file_path, sheets) {
  rd <- function(s) { dt <- as.data.table(read_excel(file_path, sheet = s)); setnames(dt, trimws(names(dt))); dt }
  players <- rd("Players"); games <- rd("Games"); prof <- rd("Profiles"); pool <- rd("MinPool")
  params <- if ("Params" %in% sheets) rd("Params") else data.table(param = character(), value = numeric())
  gpat <- if ("GamePatterns" %in% sheets) rd("GamePatterns") else NULL
  sd_names <- grep("^SD\\d+_IDs$", sheets, value = TRUE)
  sd_ids <- if (length(sd_names)) setNames(lapply(sd_names, rd), sub("_IDs$", "", sd_names)) else list()
  games[, SimKey := paste0(HomeTeam, "_vs_", AwayTeam)]
  slate <- copy(players); setnames(slate, "Name", "Player")
  slate <- merge(slate, games[, .(GameKey, SimKey, GameTime, GameRank, OverUnder, HomeSpread, ShowdownFile)], by = "GameKey", all.x = TRUE)
  slate <- unique(slate, by = "Player")
  cat(sprintf("NBA v2 input: %d players | %d games | %d profile rows | %d SD tabs\n", nrow(slate), nrow(games), nrow(prof), length(sd_ids)))
  list(v2 = list(profiles = prof, minpool = pool, params = params, patterns = gpat), slate = slate, games = games, sd_ids = sd_ids,
       sim_games = list(), team_data = list())
}

run_nba_simulation_v2 <- function(input_data, n_sims = 10000, config = NULL, progress_callback = NULL) {
  cb <- function(d, v) { if (!is.null(progress_callback)) progress_callback(d, v); cat(sprintf("  [%.0f%%] %s\n", v * 100, d)); flush.console() }
  t0 <- proc.time(); V <- input_data$v2; slate <- copy(input_data$slate)
  pget <- function(k, d) { p <- V$params[param == k, value]; if (length(p)) as.numeric(p[1]) else d }
  sg <- pget("sigma_rate", 0.15); rscale <- pget("rate_scale", 1)   # rate_scale: 1 regular season, about 0.95 playoffs (2024-26: oracle-minute bias +2.1 in playoffs, -0.3 regular)
  # Fixed seeds (21 Oct 2026): with Params `seed` or env GTS_NBA_SEED set, every player's draws (and every game's minutes pattern) come from
  # a stream seeded by (seed, name, n_sims), so a rerun after news differs only for the players whose inputs changed (plus their team's
  # minute ranks and scoring anchor). Unset = the old behaviour, one global stream.
  sb <- pget("seed", NA_real_); if (is.na(sb)) sb <- suppressWarnings(as.numeric(Sys.getenv("GTS_NBA_SEED", NA)))
  seed_hash <- function(...) { z <- as.numeric(utf8ToInt(paste(..., sep = "|"))); as.integer((sum(z * ((seq_along(z) * 2654435761) %% 1000003)) + sb * 7919) %% 2147483629) }
  slate <- slate[!is.na(Mins) & Mins > 0]
  prof <- V$profiles; setkey(prof, Name)
  pool <- V$minpool; bk <- unique(pool[, .(bucket, lo, hi)]); setorder(bk, lo)
  ratios <- split(pool$ratio, pool$bucket)
  stats <- c("pts", "tpm", "fgm", "ftm", "reb", "ast", "stl", "blk", "tov")
  # Game-level minutes patterns (blowouts, early exits, foul trouble, overtime, teammates absorbing minutes): one real game per sim and
  # game, matched on the expected margin; each team's players take the minutes ratio of the same expected-minutes rank in that game.
  # This is what gives teammates (+0.03) and opponents (+0.02) their real correlation (NBA/review/game_resample.R).
  gm <- input_data$games; n_p <- nrow(slate)
  draw_pass <- function(n_sims, cf) {   # cf: named factor per team on its shooting stats (anchors the team's level to the market total / spread)
  pat <- V$patterns; rk_ratio <- list()
  if (!is.null(pat) && nrow(pat)) {
    slate[, rk := frank(-Mins, ties.method = "first"), by = Team]
    for (g in unique(slate$GameKey)) {
      gr <- gm[GameKey == g][1]; sp <- -as.numeric(gr$HomeSpread); bkt <- if (is.na(sp)) 4L else findInterval(sp, c(-9, -5, -2, 2, 5, 9)) + 1L
      rows <- which(pat$bk == bkt); if (length(rows) < 30) rows <- seq_len(nrow(pat))
      if (!is.na(sb)) set.seed(seed_hash("game", g, n_sims))
      ix <- sample(rows, n_sims, TRUE)
      rk_ratio[[g]] <- list(home = as.matrix(pat[ix, paste0("h", 1:10), with = FALSE]), away = as.matrix(pat[ix, paste0("a", 1:10), with = FALSE]), home_team = gr$HomeTeam)
    }
  }
  n_p <- nrow(slate); cb("Drawing player scenarios...", 0.05)
  M <- setNames(lapply(c(stats, "min", "dk", "fd"), function(s) matrix(0, n_p, n_sims)), c(stats, "min", "dk", "fd"))   # "min": the drawn minutes, kept for the stat quantiles (22 Oct 2026); draws nothing
  rr <- function(x) floor(x + runif(length(x)))
  for (i in seq_len(n_p)) {
    if (!is.na(sb)) set.seed(seed_hash("player", slate$Player[i], n_sims))
    h <- prof[.(slate$Player[i])]
    if (!nrow(h) || is.na(h$min[1])) next
    h <- h[min >= 1]; if (!nrow(h)) next
    j <- sample.int(nrow(h), n_sims, TRUE, prob = h$w * h$min)
    b <- bk[slate$Mins[i] >= lo & slate$Mins[i] < hi][1, bucket]; if (is.na(b)) b <- bk$bucket[nrow(bk)]
    ratio <- sample(ratios[[b]], n_sims, TRUE)   # independent minutes ratio; replaced by the game pattern below when there is one
    rp <- rk_ratio[[slate$GameKey[i]]]
    if (!is.null(rp) && slate$rk[i] <= 10) { pr <- if (slate$Team[i] == rp$home_team) rp$home[, slate$rk[i]] else rp$away[, slate$rk[i]]; ratio <- ifelse(is.na(pr), ratio, pr) }
    mins <- pmin(slate$Mins[i] * ratio, 48)
    ra <- if ("RateAdj" %in% names(slate)) slate$RateAdj[i] else 1; if (is.na(ra)) ra <- 1   # optional per-player rate multiplier (Players tab RateAdj; 1 = none)
    sc <- mins / h$min[j] * rscale * ra * exp(rnorm(n_sims, 0, sg) - sg^2 / 2)
    cft <- cf[[slate$Team[i]]]; if (is.null(cft) || is.na(cft)) cft <- 1
    for (s in stats) M[[s]][i, ] <- rr(h[[s]][j] * sc * (if (s %in% c("pts", "fgm", "tpm", "ftm")) cft else 1))
    M$min[i, ] <- mins
    if (n_sims >= 1000 && i %% 25 == 0) cb(sprintf("Drawing player scenarios (%d/%d)...", i, n_p), 0.05 + 0.8 * i / n_p)
  }
  M }
  # Anchor each team's average points to the market: implied team points = (total -/+ spread) / 2. A short pass with no anchor measures
  # what the draws give; the factor (clipped to 0.85-1.15) then scales the shooting stats, a level shift that leaves the variance alone.
  cf <- as.list(setNames(rep(1, uniqueN(slate$Team)), unique(slate$Team)))
  if (isTRUE(pget("anchor_total", 1) == 1)) {
    for (iter in 1:2) {
    M0 <- draw_pass(1500L, cf); tp <- tapply(rowMeans(pmax(M0$pts, 2 * M0$fgm + pmin(M0$tpm, M0$fgm) + M0$ftm)), slate$Team, sum)
    for (g in unique(slate$GameKey)) { gr <- gm[GameKey == g][1]; T_ <- as.numeric(gr$OverUnder); hs <- as.numeric(gr$HomeSpread)
      if (is.na(T_) || is.na(hs)) next
      for (side in list(c(gr$HomeTeam, (T_ - hs) / 2), c(gr$AwayTeam, (T_ + hs) / 2))) { tm <- side[1]; if (!is.na(tp[tm]) && tp[tm] > 0) cf[[tm]] <- min(max(cf[[tm]] * as.numeric(side[2]) / tp[tm], 0.85), 1.15) } }
    }
    cat("  team scoring anchor:", paste(sprintf("%s %.2f", names(cf), unlist(cf)), collapse = " | "), "\n")
  }
  M <- draw_pass(n_sims, cf)
  cb("Scoring...", 0.9)
  # keep the box-score identities DK scoring relies on: threes cannot exceed field goals, points cover the makes
  M$tpm <- pmin(M$tpm, M$fgm); M$pts <- pmax(M$pts, 2 * M$fgm + M$tpm + M$ftm)
  M$dk <- dk_score_nba(M$pts, M$tpm, M$reb, M$ast, M$stl, M$blk, M$tov)
  M$fd <- fd_score_nba(M$pts, M$fgm, M$tpm, M$reb, M$ast, M$stl, M$blk, M$tov)
  pn <- slate$Player
  sim_results <- data.table(SimID = rep(seq_len(n_sims), each = n_p), Player = rep(pn, times = n_sims),
                            DKScore = as.vector(M$dk), FDScore = as.vector(M$fd))
  for (s in c("fgm", "ftm", "reb", "ast", "stl", "blk")) sim_results[[s]] <- as.integer(as.vector(M[[s]]))
  sim_results[["to"]] <- as.integer(as.vector(M$tov)); sim_results[["tpm"]] <- as.integer(as.vector(M$tpm))
  sim_results[["pts"]] <- as.integer(as.vector(M$pts)); sim_results[["twom"]] <- as.integer(as.vector(pmax(M$fgm - M$tpm, 0)))
  cb("Building metadata...", 0.95)
  keep <- intersect(c("Player", "DKID", "FDID", "DKSalary", "FDSalary", "DKPos", "FDPos", "DKOwn", "FDOwn", "Team", "GameKey", "SimKey",
                      "GameTime", "GameRank", "OverUnder", "HomeSpread", "Mins", "ShowdownFile"), names(slate))
  # other classic draft groups on the same workbook (DKID_<dg>, DKSalary_<dg>, DKPos_<dg>): kept for the app's SLATE picker (20 Oct 2026)
  keep <- c(keep, grep("^(DKID|DKSalary|DKPos|DKOwn)_[0-9]+$", names(slate), value = TRUE))
  metadata <- unique(slate[, ..keep], by = "Player")
  metadata[, GameTimeSort := as.numeric(as.POSIXct(paste(Sys.Date(), GameTime), format = "%Y-%m-%d %I:%M %p", tz = "America/New_York"))]
  if (length(input_data$sd_ids)) {
    sd_all <- rbindlist(lapply(names(input_data$sd_ids), function(n) { dt <- copy(input_data$sd_ids[[n]]); dt[, SDFile := n]; dt }), fill = TRUE)
    setnames(sd_all, "Name", "Player"); sd_all[, Player := trimws(iconv(Player, to = "ASCII//TRANSLIT"))]
    for (cc in c("CPT_Own", "UTIL_Own")) if (!cc %in% names(sd_all)) sd_all[[cc]] <- NA_real_   # optional showdown ownership (percent), 21 Oct 2026
    sd_sub <- sd_all[, .(Player, Team, SDFile, CPTID = CPT_ID, CPTSalary = as.numeric(CPT_Salary), SDID = as.character(UTIL_ID), SDSalary = as.numeric(UTIL_Salary), CPTOwn = as.numeric(CPT_Own), SDOwn = as.numeric(UTIL_Own))]
    if (!"ShowdownFile" %in% names(metadata)) metadata[, ShowdownFile := NA_character_]
    metadata <- merge(metadata, sd_sub, by.x = c("Player", "Team", "ShowdownFile"), by.y = c("Player", "Team", "SDFile"), all.x = TRUE)
  }
  has_fd <- "FDSalary" %in% names(metadata) && any(!is.na(metadata$FDSalary) & metadata$FDSalary > 0)
  has_sd <- "CPTSalary" %in% names(metadata) && any(!is.na(metadata$CPTSalary) & metadata$CPTSalary > 0)
  cat(sprintf("  NBA v2 sim complete: %d sims | %d players | %.1fs\n", n_sims, nrow(metadata), (proc.time() - t0)["elapsed"]))
  tm <- slate$Team
  pm <- data.table(Player = pn, Team = tm, DKAvgFP = round(rowMeans(M$dk), 1), FDAvgFP = round(rowMeans(M$fd), 1), AvgFP = round(rowMeans(M$dk), 1),
                   pts = round(rowMeans(M$pts), 1), tpm = round(rowMeans(M$tpm), 1), twom = round(rowMeans(pmax(M$fgm - M$tpm, 0)), 1),
                   ftm = round(rowMeans(M$ftm), 1), reb = round(rowMeans(M$reb), 1), ast = round(rowMeans(M$ast), 1),
                   stl = round(rowMeans(M$stl), 1), blk = round(rowMeans(M$blk), 1), to = round(rowMeans(M$tov), 1),
                   DKPos = slate$DKPos, FDPos = if ("FDPos" %in% names(slate)) slate$FDPos else NA_character_)
  setorder(pm, Team, -DKAvgFP)
  teams <- sort(unique(tm))
  tmeans <- rbindlist(lapply(teams, function(t) { ix <- which(tm == t)
    data.table(Team = t, DKAvgFP = round(mean(colSums(M$dk[ix, , drop = FALSE])), 1), FDAvgFP = round(mean(colSums(M$fd[ix, , drop = FALSE])), 1),
               AvgFP = round(mean(colSums(M$dk[ix, , drop = FALSE])), 1), pts = round(mean(colSums(M$pts[ix, , drop = FALSE])), 1)) }), fill = TRUE)
  setorder(tmeans, -DKAvgFP)
  svis <- list(teams = teams, player_means = pm, team_means = tmeans)
  # Engine review (stat_quantiles.R): the drawn minutes per player and per team (the sheet's mean minutes scaled by the drawn ratio / game pattern).
  # Off unless the review's re-sim worker sets options(gts.stat_quantiles = TRUE); reads M, draws no random numbers; a failure is a warning.
  if (exists("gts_stat_q_on") && gts_stat_q_on())
    svis <- gts_stat_attach(svis, function() {
      Dm <- data.table(SimID = rep(seq_len(n_sims), each = n_p), player = rep(pn, times = n_sims), team = rep(tm, times = n_sims), min = as.vector(M$min))
      Tm <- Dm[, .(min = sum(min)), by = .(SimID, team)]
      list(gts_stat_summ(Dm, c(Player = "player", Team = "team"), list(min = "min"), "player", list(min = c(20, 30, 36, 40))),
           gts_stat_summ(Tm, c(Team = "team"), list(min = "min"), "team"))
    })
  list(sim_results = sim_results[Player %in% metadata$Player], metadata = metadata, has_fd = has_fd, has_sd = has_sd,
       sport_visuals = svis)
}
