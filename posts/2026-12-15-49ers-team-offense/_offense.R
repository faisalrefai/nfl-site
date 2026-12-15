# 49ers 2026 team offense: season, game-by-game, and NFL comparison.
# Data: nflverse play-by-play (nflfastR), 2026 regular season.
# Usage: Rscript _offense.R path/to/play_by_play_2026.csv [last_week]
#   (download from https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_2026.csv)
library(data.table)

args <- commandArgs(trailingOnly = TRUE)
last_week <- if (length(args) >= 2) as.integer(args[2]) else 99L
pbp <- fread(args[1])
pbp <- pbp[season_type == "REG" & week <= last_week]

# Scrimmage plays: real pass or run plays, no two-point tries, no penalties that wiped the play
plays <- pbp[play_type %in% c("pass", "run") & two_point_attempt == 0 & !is.na(epa) & !is.na(posteam)]

# Points scored per team-game (final score)
fin <- pbp[, .SD[.N], by = game_id][, .(game_id, home_team, away_team, home_score, away_score)]
pts <- rbind(fin[, .(game_id, posteam = home_team, points = home_score)],
             fin[, .(game_id, posteam = away_team, points = away_score)])

offense_stats <- function(by) {
  base <- plays[, .(
    plays    = .N,
    epa      = mean(epa),
    success  = mean(success),
    pass_epa = mean(epa[pass == 1]),
    rush_epa = mean(epa[rush == 1]),
    ypp      = mean(yards_gained, na.rm = TRUE),
    dropbacks = sum(pass == 1),
    sacks    = sum(sack == 1),
    int      = sum(interception == 1),
    fum      = sum(fumble_lost == 1 & fumbled_1_team == posteam, na.rm = TRUE),
    games    = uniqueN(game_id)
  ), by = by]

  third <- pbp[down == 3 & !is.na(posteam) & two_point_attempt == 0 &
               (third_down_converted == 1 | third_down_failed == 1),
               .(third_att = .N, third_conv = sum(third_down_converted == 1)), by = by]

  drive_key <- unique(c(by, "game_id", "fixed_drive"))
  drives <- plays[, .(rz = any(yardline_100 <= 20),
                      td = fixed_drive_result[1] == "Touchdown"), by = drive_key]
  rz <- drives[rz == TRUE, .(rz_trips = .N, rz_td = sum(td)), by = by]

  gp <- merge(unique(plays[, unique(c(by, "game_id")), with = FALSE]), pts, by = c("game_id", "posteam"))
  ppts <- gp[, .(points = sum(points)), by = by]

  out <- Reduce(function(a, b) merge(a, b, by = by, all.x = TRUE), list(base, third, rz, ppts))
  out[, `:=`(
    sack_rate = sacks / dropbacks,
    third_pct = third_conv / third_att,
    rz_td_pct = rz_td / rz_trips,
    giveaways = int + fum,
    give_pg   = (int + fum) / games,
    ppg       = points / games
  )]
  out[]
}

team  <- offense_stats("posteam")
games <- offense_stats(c("posteam", "game_id", "week", "defteam", "home_team"))
sf_games <- games[posteam == "SF"][order(week)]
sf_games[, opp := ifelse(home_team == "SF", defteam, paste0("@", defteam))]

# League average: every play / drive pooled
plays[, all := "NFL"]; pbp[, all := "NFL"]
lg_base <- plays[, .(plays = .N, epa = mean(epa), success = mean(success),
                     pass_epa = mean(epa[pass == 1]), rush_epa = mean(epa[rush == 1]),
                     ypp = mean(yards_gained, na.rm = TRUE), sack_rate = sum(sack == 1) / sum(pass == 1))]
lg3 <- pbp[down == 3 & !is.na(posteam) & two_point_attempt == 0 & (third_down_converted == 1 | third_down_failed == 1),
           .(third_pct = mean(third_down_converted == 1))]
lgrz <- plays[, .(rz = any(yardline_100 <= 20), td = fixed_drive_result[1] == "Touchdown"),
              by = .(game_id, fixed_drive)][rz == TRUE, .(rz_td_pct = mean(td))]
team_games <- sum(team$games)
league <- cbind(lg_base, lg3, lgrz, data.table(ppg = sum(team$points) / team_games,
                                               give_pg = sum(team$giveaways) / team_games))

rk <- function(x, high_good = TRUE) frank(if (high_good) -x else x, ties.method = "min")
team[, `:=`(r_ppg = rk(ppg), r_epa = rk(epa), r_succ = rk(success), r_pass = rk(pass_epa),
            r_rush = rk(rush_epa), r_ypp = rk(ypp), r_sack = rk(sack_rate, FALSE),
            r_third = rk(third_pct), r_rz = rk(rz_td_pct), r_give = rk(give_pg, FALSE))]

pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
sgn <- function(x) sub("^-", "−", sprintf("%+.3f", x))
ord <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th", c("th","st","nd","rd",rep("th",6))[n %% 10 + 1]))

s <- team[posteam == "SF"]
cat("\n== SF season ==\n"); print(s)
cat("\n| **Season** | |", s$points, "|", s$plays, "|", sgn(s$epa), "|", pct(s$success), "|", sprintf("%.1f", s$ypp), "|",
    sgn(s$pass_epa), "|", sgn(s$rush_epa), "|", pct(s$third_pct), "|", sprintf("%d/%d", s$rz_td, s$rz_trips), "|",
    s$sacks, "|", s$giveaways, "|\n")
invisible(sf_games[, cat("|", week, "|", opp, "|", points, "|", plays, "|", sgn(epa), "|", pct(success), "|", sprintf("%.1f", ypp), "|",
               sgn(pass_epa), "|", sgn(rush_epa), "|", pct(third_pct), "|", sprintf("%d/%d", rz_td, rz_trips), "|",
               sacks, "|", giveaways, "|\n"), by = week])
cat("\nojs games: "); sf_games[, cat(sprintf('{g: "%d %s", epa: %.3f}, ', week, opp, epa))]
cat("\n\nComparison:\n")
cmp <- list(c("Points per game", "ppg", "r_ppg"), c("EPA/play", "epa", "r_epa"), c("Success rate", "success", "r_succ"),
            c("Yards per play", "ypp", "r_ypp"), c("EPA/dropback", "pass_epa", "r_pass"), c("EPA/rush", "rush_epa", "r_rush"),
            c("3rd-down conversion %", "third_pct", "r_third"), c("Red zone TD %", "rz_td_pct", "r_rz"),
            c("Sack rate allowed", "sack_rate", "r_sack"), c("Giveaways per game", "give_pg", "r_give"))
fmt <- function(k, v) switch(k, epa = , pass_epa = , rush_epa = sgn(v), ppg = , ypp = sprintf("%.1f", v),
                             give_pg = sprintf("%.2f", v), pct(v))
for (m in cmp) cat("|", m[1], "|", fmt(m[2], s[[m[2]]]), "|", fmt(m[2], league[[m[2]]]), "|", ord(s[[m[3]]]), "|\n")

cat("\nojs teams (best first): ")
invisible(team[order(-epa), cat(sprintf('{team: "%s", epa: %.3f}, ', posteam, epa)), by = posteam])
cat("\n\nmax week:", max(pbp$week), "\n")

# ---- QB alignment: shotgun vs under center, by pass/run ----
plays[, align := ifelse(shotgun == 1, "Shotgun", "Under center")]
plays[, kind := ifelse(pass == 1, "Pass", "Run")]
al <- plays[posteam == "SF", .(n = .N, ypp = mean(yards_gained, na.rm = TRUE), epa = mean(epa), succ = mean(success)), by = .(align, kind)]
al_lg <- plays[, .(lg_epa = mean(epa)), by = .(align, kind)]
al <- merge(al, al_lg, by = c("align", "kind"))[order(-n)]
cat("\nAlignment:\n")
invisible(al[, cat("|", align, "|", kind, "|", n, "|", pct(n / sum(al$n), 0), "|", sprintf("%.1f", ypp), "|", sgn(epa), "|", pct(succ, 0), "|", sgn(lg_epa), "|\n"), by = .(align, kind)])
cat("SF shotgun share:", pct(plays[posteam == "SF", mean(shotgun == 1)]), " NFL:", pct(plays[, mean(shotgun == 1)]), "\n")
