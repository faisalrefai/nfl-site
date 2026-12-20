# 49ers 2026 defense: season, game-by-game, and NFL comparison.
# Data: nflverse play-by-play (nflfastR), 2026 regular season.
# Usage: Rscript _defense.R path/to/play_by_play_2026.csv [last_week]
#   (download from https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_2026.csv.gz)
library(data.table)

args <- commandArgs(trailingOnly = TRUE)
pbp <- fread(args[1])
last_week <- if (length(args) >= 2) as.integer(args[2]) else 99L
pbp <- pbp[season_type == "REG" & week <= last_week]

# Scrimmage plays: real pass or run plays, no two-point tries, no penalties that wiped the play
plays <- pbp[play_type %in% c("pass", "run") & two_point_attempt == 0 & !is.na(epa) & !is.na(defteam)]

passer_rating <- function(cmp, att, yds, td, int) {
  cl <- function(x) pmin(pmax(x, 0), 2.375)
  a <- cl((cmp / att - 0.3) * 5); b <- cl((yds / att - 3) * 0.25)
  c <- cl(td / att * 20);         d <- cl(2.375 - int / att * 25)
  (a + b + c + d) / 6 * 100
}

# Per-play and per-drive building blocks, keyed by defense (and game)
defense_stats <- function(by) {
  base <- plays[, .(
    plays   = .N,
    epa     = mean(epa),
    success = mean(success),
    sacks   = sum(sack == 1),
    dropbacks_sack_base = sum(pass_attempt == 1),          # pass attempts + sacks (no scrambles)
    att     = sum(complete_pass == 1 | incomplete_pass == 1 | interception == 1),
    cmp     = sum(complete_pass == 1),
    yds     = sum(passing_yards[sack == 0], na.rm = TRUE),
    ptd     = sum(pass_touchdown == 1),
    int     = sum(interception == 1),
    fum     = sum(fumble_lost == 1 & fumbled_1_team == posteam, na.rm = TRUE),  # offense fumbled and lost it
    games   = uniqueN(game_id)
  ), by = by]

  third <- pbp[down == 3 & !is.na(defteam) & two_point_attempt == 0 &
               (third_down_converted == 1 | third_down_failed == 1),
               .(third_att = .N, third_conv = sum(third_down_converted == 1)), by = by]

  # Red zone trips: opponent drives with a scrimmage snap inside the 20
  drive_key <- unique(c(by, "game_id", "fixed_drive"))
  drives <- plays[, .(rz = any(yardline_100 <= 20),
                      td = fixed_drive_result[1] == "Touchdown"),
                  by = drive_key]
  rz <- drives[rz == TRUE, .(rz_trips = .N, rz_td = sum(td)), by = by]

  out <- Reduce(function(x, y) merge(x, y, by = by, all.x = TRUE), list(base, third, rz))
  out[, `:=`(
    sack_rate  = sacks / dropbacks_sack_base,
    opp_rating = passer_rating(cmp, att, yds, ptd, int),
    third_pct  = third_conv / third_att,
    rz_td_pct  = rz_td / rz_trips,
    takeaways  = int + fum,
    take_pg    = (int + fum) / games
  )]
  out[]
}

team <- defense_stats("defteam")
games <- defense_stats(c("defteam", "game_id", "week", "posteam", "home_team"))
sf_games <- games[defteam == "SF"][order(week)]
sf_games[, opp := ifelse(home_team == "SF", posteam, paste0("@", posteam))]

# League average: every play / drive in the NFL pooled together
plays[, all := "NFL"]; pbp[, all := "NFL"]
league <- defense_stats("all")
team_games <- nrow(unique(plays[, .(game_id, defteam)]))
league[, take_pg := takeaways / team_games]

# Ranks among 32 defenses (1 = best)
rk <- function(x, high_good = FALSE) frank(if (high_good) -x else x, ties.method = "min")
team[, `:=`(r_epa = rk(epa), r_succ = rk(success), r_sack = rk(sack_rate, TRUE),
            r_rate = rk(opp_rating), r_third = rk(third_pct), r_rz = rk(rz_td_pct),
            r_take = rk(take_pg, TRUE))]

cols <- c("plays", "epa", "success", "sack_rate", "opp_rating", "third_conv", "third_att",
          "third_pct", "rz_td", "rz_trips", "rz_td_pct", "int", "fum", "takeaways", "take_pg")
cat("\n== SF season ==\n");   print(team[defteam == "SF", c(cols, grep("^r_", names(team), value = TRUE)), with = FALSE])
cat("\n== SF by game ==\n");  print(sf_games[, c("week", "opp", cols), with = FALSE])
cat("\n== NFL pooled ==\n");  print(league[, ..cols])
cat("\n== Mean of 32 teams ==\n"); print(team[, lapply(.SD, mean), .SDcols = cols])
cat("\n== Best/worst EPA allowed ==\n"); print(team[order(epa), .(defteam, epa, success, games)])

# ---- Markdown rows for the post ----
pct  <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
sgn  <- function(x) sub("^-", "−", sprintf("%+.3f", x))
ord  <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th", c("th","st","nd","rd",rep("th",6))[n %% 10 + 1]))
s <- team[defteam == "SF"]
cat("\n| **Season** | |", s$plays, "|", sgn(s$epa), "|", pct(s$success), "|", s$sacks, "|", pct(s$sack_rate), "|",
    sprintf("%.1f", s$opp_rating), "|", pct(s$third_pct), "|", sprintf("%d/%d", s$rz_td, s$rz_trips), "|", s$takeaways, "|\n")
sf_games[, cat("|", week, "|", opp, "|", plays, "|", sgn(epa), "|", pct(success), "|", sacks, "|", pct(sack_rate), "|",
               sprintf("%.1f", opp_rating), "|", pct(third_pct), "|", sprintf("%d/%d", rz_td, rz_trips), "|", takeaways, "|\n"),
         by = week]
cat("\nojs: "); sf_games[, cat(sprintf('{g: "%d %s", epa: %.3f}, ', week, opp, epa))]
cat("\n\nComparison:\n")
cmp <- list(c("EPA/play allowed", "epa", "r_epa"), c("Success rate allowed", "success", "r_succ"),
            c("Sack rate", "sack_rate", "r_sack"), c("Opponent passer rating", "opp_rating", "r_rate"),
            c("3rd-down conversion % allowed", "third_pct", "r_third"), c("Red zone TD % allowed", "rz_td_pct", "r_rz"),
            c("Takeaways per game", "take_pg", "r_take"))
fmt <- function(k, v) switch(k, epa = sgn(v), opp_rating = sprintf("%.1f", v), take_pg = sprintf("%.2f", v), pct(v))
for (m in cmp) cat("|", m[1], "|", fmt(m[2], s[[m[2]]]), "|", fmt(m[2], league[[m[2]]]), "|", ord(s[[m[3]]]), "|\n")
cat("\nEPA/pass allowed SF:", sgn(plays[defteam=="SF" & pass==1, mean(epa)]), " rush:", sgn(plays[defteam=="SF" & rush==1, mean(epa)]), "\n")
cat("NFL pass:", sgn(plays[pass==1, mean(epa)]), " rush:", sgn(plays[rush==1, mean(epa)]), "\n")
pr <- plays[, .(p = mean(epa[pass==1]), r = mean(epa[rush==1])), by = defteam][, `:=`(rp = rank(p), rr = rank(r))]
print(pr[defteam=="SF"])
print(team[order(r_take)][1:6, .(defteam, takeaways, games, take_pg)])

# ---- 3rd-down conversion % allowed by distance ----
td3 <- pbp[down == 3 & !is.na(defteam) & two_point_attempt == 0 &
           (third_down_converted == 1 | third_down_failed == 1)]
td3[, bucket := cut(ydstogo, c(0, 4, 7, 10, Inf),
                    labels = c("3rd and short (1-4 yards)", "3rd and medium (5-7 yards)",
                               "3rd and long (8-10 yards)", "3rd and very long (11+ yards)"))]
bt <- td3[, .(att = .N, conv = sum(third_down_converted == 1)), by = .(defteam, bucket)][, pct := conv / att]
bt[, rank := frank(pct, ties.method = "min"), by = bucket]
bl <- td3[, .(att = .N, conv = sum(third_down_converted == 1)), by = bucket][, pct := conv / att]
cat("\n3rd down by distance:\n")
for (b in levels(td3$bucket)) {
  x <- bt[defteam == "SF" & bucket == b]; l <- bl[bucket == b]
  cat("|", b, "|", sprintf("%d/%d", x$conv, x$att), "|", pct(x$pct), "|", pct(l$pct), "|", ord(x$rank), "|\n")
}

# ---- All 32 defenses: EPA/play allowed (horizontal bar chart under the comparison table) ----
cat("\nojs teams (best first): ")
invisible(team[order(epa), cat(sprintf('{team: "%s", epa: %.3f}, ', defteam, epa)), by = defteam])
cat("\n")
