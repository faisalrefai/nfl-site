# QB efficiency chart: CPOE (x) vs EPA per play (y), 2026 regular season.
# Data: nflverse play-by-play (nflfastR) + nflverse team colors.
# Usage: Rscript _qb.R path/to/play_by_play_2026.csv.gz path/to/teams_colors_logos.csv [last_week] [min_plays]
#   pbp:    https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_2026.csv.gz
#   colors: https://raw.githubusercontent.com/nflverse/nflverse-pbp/master/teams_colors_logos.csv
# Prints the `qbs` ojs array to paste into index.qmd.
library(data.table)

args <- commandArgs(trailingOnly = TRUE)
last_week <- if (length(args) >= 3) as.integer(args[3]) else 99L
min_plays <- if (length(args) >= 4) as.integer(args[4]) else 200L

pbp <- fread(args[1])
cols <- fread(args[2])[, .(team_abbr, team_color, team_color2)]
pbp <- pbp[season_type == "REG" & week <= last_week]

# Same play set as rbsdm.com: QB dropbacks (passes, sacks, scrambles), QB runs, and penalty plays.
# nflfastR's `id`/`name` is the passer on dropbacks and the rusher on runs.
plays <- pbp[(pass == 1 | rush == 1) & !is.na(epa) & !is.na(id)]
qb_ids <- plays[qb_dropback == 1, .N, by = id][N >= 50, id]   # people who actually play QB
plays <- plays[id %in% qb_ids]

qb <- plays[, .(
  plays = .N,
  epa   = mean(epa),
  cpoe  = mean(cpoe, na.rm = TRUE),
  team  = names(sort(table(posteam), decreasing = TRUE))[1],
  name  = names(sort(table(name), decreasing = TRUE))[1]
), by = id][plays >= min_plays][order(-epa)]

qb <- merge(qb, cols, by.x = "team", by.y = "team_abbr", all.x = TRUE)[order(-epa)]
qb[, color := team_color]

lg <- plays[, .(epa = mean(epa), cpoe = mean(cpoe, na.rm = TRUE))]
cat(sprintf("Weeks 1-%d, min %d plays, %d QBs. League (QB plays) EPA %.3f, CPOE %.2f\n",
            max(pbp$week), min_plays, nrow(qb), lg$epa, lg$cpoe))
print(qb[, .(name, team, plays, epa = round(epa, 3), cpoe = round(cpoe, 1))])
cat(sprintf("Mean of qualified QBs: EPA %.3f, CPOE %.2f\n", mean(qb$epa), mean(qb$cpoe)))

cat("\nojs qbs = [\n")
cat(paste0("  {qb: \"", qb$name, "\", team: \"", qb$team, "\", plays: ", qb$plays,
           ", cpoe: ", sprintf("%.1f", qb$cpoe), ", epa: ", sprintf("%.3f", qb$epa),
           ", color: \"", qb$color, "\"}", collapse = ",\n"))
cat("\n]\n")
