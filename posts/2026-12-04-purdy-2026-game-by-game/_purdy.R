# Brock Purdy 2026: by-quarter EPA and game-by-game passing, with NFL comparison.
# Data: nflverse play-by-play (nflfastR) and nflverse's copy of ESPN QBR.
# Usage: Rscript _purdy.R play_by_play_2026.csv qbr_week_level.csv qbr_season_level.csv [last_week]
#   pbp: https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_2026.csv.gz
#   QBR: https://github.com/nflverse/nflverse-data/releases/download/espn_data/qbr_week_level.csv (and qbr_season_level.csv)
library(data.table)
args <- commandArgs(trailingOnly = TRUE)
last_week <- if (length(args) >= 4) as.integer(args[4]) else 99
pbp <- fread(args[1])[season_type == "REG" & week <= last_week]
qbr_w <- fread(args[2])[season == 2026 & season_type == "Regular"]
qbr_s <- fread(args[3])[season == 2026 & season_type == "Regular"]
QB <- "B.Purdy"

sgn <- function(x) sub("^-", "−", sprintf("%+.3f", x))
pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
ord <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th", c("th","st","nd","rd",rep("th",6))[n %% 10 + 1]))
rating <- function(cmp, att, yds, td, int) {
  cl <- function(x) pmin(pmax(x, 0), 2.375)
  (cl((cmp/att - 0.3) * 5) + cl((yds/att - 3) * 0.25) + cl(td/att * 20) + cl(2.375 - int/att * 25)) / 6 * 100
}

# ---- "By quarter" section (dropbacks + designed runs) ----
q <- pbp[play_type %in% c("pass", "run") & two_point_attempt == 0 & !is.na(epa) & posteam == "SF" &
         (passer_player_name == QB | rusher_player_name == QB)]
cat("== By quarter ==\n")
invisible(q[qtr <= 4, cat("|", paste0("Q", qtr), "|", .N, "|", sgn(mean(epa)), "|", pct(mean(success)), "|\n"), by = qtr])
cat("| Season |", nrow(q), "|", sgn(mean(q$epa)), "|", pct(mean(q$success)), "|\n")

# ---- "Game by game" and "vs. NFL average" sections ----
pa <- pbp[!is.na(passer_player_name) & (complete_pass == 1 | incomplete_pass == 1 | interception == 1) & two_point_attempt == 0]
box <- function(d, by) d[, .(att = .N, cmp = sum(complete_pass), yds = sum(passing_yards, na.rm = TRUE),
                             td = sum(pass_touchdown), int = sum(interception)), by = by]
db <- pbp[qb_dropback == 1 & !is.na(epa) & !is.na(name)]
pg <- merge(box(pa[passer_player_name == QB], c("week", "game_id", "home_team", "defteam")),
            db[name == QB, .(epa = mean(epa)), by = week], by = "week")
pg <- merge(pg, qbr_w[name_short == "B. Purdy", .(week = game_week, qbr = qbr_total)], by = "week", all.x = TRUE)
pg[, opp := ifelse(home_team == "SF", defteam, paste0("@", defteam))]

# Season, all passers
ps <- box(pa, c("passer_player_name", "posteam"))[order(-att)][, .SD[1], by = passer_player_name]
tg <- pbp[, .(g = uniqueN(game_id)), by = posteam]
ps <- merge(ps, tg, by = "posteam")
ps <- merge(ps, db[, .(epa = mean(epa)), by = .(passer_player_name = name)], by = "passer_player_name", all.x = TRUE)
quals <- ps[att >= 14 * g]
quals[, `:=`(cp = cmp/att, rt = rating(cmp, att, yds, td, int), ya = yds/att, tdp = td/att, inp = int/att)]
s <- quals[passer_player_name == QB]
s_qbr <- qbr_s[name_short == "B. Purdy", qbr_total]
cat("\n== Season ==  qualifying QBs:", nrow(quals), "\n")
cat("| **Season** | |", s$att, "|", pct(s$cp), "|", sprintf("%.1f", s$rt), "|", sprintf("%.1f", s_qbr), "|",
    sprintf("%.2f", s$ya), "|", pct(s$tdp), "|", s$int, "|", pct(s$inp), "|", sgn(s$epa), "|\n")
invisible(pg[order(week), cat("|", week, "|", opp, "|", att, "|", pct(cmp/att), "|", sprintf("%.1f", rating(cmp, att, yds, td, int)), "|",
                    sprintf("%.1f", qbr), "|", sprintf("%.2f", yds/att), "|", pct(td/att), "|", int, "|", pct(int/att), "|", sgn(epa), "|\n"), by = week])
cat("\nojs: "); invisible(pg[order(week), cat(sprintf('{g: "%d %s", epa: %.3f}, ', week, opp, epa))])

# Comparison
allp <- pa[, .(att = .N, cmp = sum(complete_pass), yds = sum(passing_yards, na.rm = TRUE), td = sum(pass_touchdown), int = sum(interception))]
qq <- qbr_s[qualified == TRUE]
rk <- function(x, v, hi = TRUE) sum(if (hi) x > v else x < v) + 1
cat("\n\nComparison (Purdy | avg qualifying | all passes | rank):\n")
row <- function(lbl, col, f, hi, all) cat("|", lbl, "|", f(s[[col]]), "|", f(mean(quals[[col]])), "|", all, "|", ord(rk(quals[[col]], s[[col]], hi)), "|\n")
row("Completion %", "cp", pct, TRUE, pct(allp$cmp/allp$att))
row("QB Rating", "rt", function(x) sprintf("%.1f", x), TRUE, sprintf("%.1f", allp[, rating(cmp, att, yds, td, int)]))
cat("| QBR |", sprintf("%.1f", s_qbr), "|", sprintf("%.1f", mean(qq$qbr_total)), "| n/a |", ord(rk(qq$qbr_total, s_qbr)), "| (of", nrow(qq), ")\n")
row("Yards/attempt", "ya", function(x) sprintf("%.2f", x), TRUE, sprintf("%.2f", allp$yds/allp$att))
row("TD%", "tdp", pct, TRUE, pct(allp$td/allp$att))
row("INT%", "inp", pct, FALSE, pct(allp$int/allp$att))
row("EPA/dropback", "epa", sgn, TRUE, sgn(mean(db$epa)))
