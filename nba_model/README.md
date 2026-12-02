# NBA-lite: possession-based team ratings vs the closing line

The NBA version of `nfl_model/elway_lite.py`: team ratings from free data,
walked forward with no look-ahead, scored against ESPN closing lines. The
team ratings carry a player-availability layer that adjusts each game for
who plays.

**Result so far: no edge at the close.** Out of sample the model trails the
closing spread by 0.15 points of margin error (0.33 without the player
layer) and goes 50.1% against it, below the 52.4% needed at −110.

## Setup and commands

Run from `nba_model/`. Python with pandas and numpy; no R needed.

```
python3 games.py fetch 2002-2027    # box scores + schedules (sportsdataverse)
python3 games.py build              # data/team_games.csv
python3 lines.py fetch 2016-2027    # ESPN closing lines (slow: ~100 s a season, cached)
python3 lines.py build              # data/lines.csv
python3 players.py fetch 2002-2027  # player box scores (sportsdataverse)
python3 players.py build            # player-games + player value weights
python3 nba_lite.py                 # backtest (also saves the calibration)
python3 nba_lite.py upcoming        # today + tomorrow, with the injury report
python3 nba_lite.py upcoming 1 2026-12-02   # one day from a given date
python3 nba_lite.py tune            # hyperparameter grid (even seasons, ~20 min)
```

To refresh during the season: `games.py fetch 2027 && games.py build`, then
`lines.py fetch 2027 && lines.py build` (only new games are fetched), then
`players.py fetch 2027 && players.py build`, then `nba_lite.py upcoming`.
The backtest only needs rerunning when the calibration should change.

Seasons are named by the year they end in, as in hoopR: 2025 = 2024-25.

## Files

| file | what it does |
|---|---|
| `games.py` | ESPN team box scores → one row per team per game: possessions, points, 3-point-luck-adjusted points, the four factors, rest days. |
| `lines.py` | ESPN's odds endpoint → `data/lines.csv`, the median closing spread and total per game (home perspective, negative = home favored). |
| `players.py` | Player box scores → a box plus-minus value per player-game, player ratings, projected minutes and each team's availability adjustment. |
| `injuries.py` | ESPN's injury report → each listed player's chance of playing; every fetch is also saved, timestamped, under `data/raw/injuries/`. |
| `nba_lite.py` | Walk-forward team ratings + availability, calibration, backtest vs the close. |
| `data/team_games.csv` | 65,000 team-games, 2002 to date. |
| `data/lines.csv` | 14,470 games with closing lines, 2016 to date. |
| `data/player_value_weights.csv` | The box-stat weights behind player value (fit on even seasons). |
| `data/nba_lite_coefs.json` | The calibration (margin and total), used for upcoming games. |
| `data/nba_upcoming.csv` | The latest `upcoming` run: model vs current line, injury cost per side, who's missing. |
| `data/nba_lite_preds.csv` | Every game's features and model margin/total. |
| `data/raw/` | Downloads and cached odds responses (git-ignored). |

## How it works

- **Possessions** are estimated from the box score (FGA − ORB + TOV +
  0.44 × FTA, averaged over both teams). They run about 3% above
  Basketball-Reference's, but consistently within a season, so ratings
  aren't affected.
- **Ratings** (opponent-adjusted offense and defense per team, refitted
  every game day): points per 100 possessions, the same with 3-point
  shooting luck removed (makes reset to attempts × last season's league
  3P%), the four factors, and pace.
- **Weighting:** each game counts exp(−age / 120 days), shrunk toward
  league average by 6 games. Extra off-season decay didn't help, so last
  season keeps real weight into the next.
- **Calibration** turns ratings into a margin and a total and carries home
  court (2.4 points) and back-to-backs (−1.7 for a tired home team, +2.3
  for a tired visitor).
- **Player value** is a box-score plus-minus built like BPM: each
  player-season's (500+ minutes, even seasons) on/off plus-minus per 100
  possessions (on-court net rating minus the team's with him off)
  regressed on his box rates per 100 (points, shots, free throws, threes,
  rebounds, assists, steals, blocks, turnovers, fouls). Steals (+1.6),
  turnovers (−1.1), blocks (+0.6) and assists (+0.6) carry the most
  weight; a made two is worth +0.7 and a miss −0.55. A player-game's
  value is what his box line implies.
- **Why player-seasons and on/off.** The first version fit single games
  against raw on-court plus-minus. A single game's box rates are mostly
  noise, which shrinks every weight toward zero and flattens stars toward
  role players (Anthony Edwards rated +2.2, level with Ayo Dosunmu), and
  raw plus-minus credits a player for his teammates. Player-season rates
  with on/off fixed both: Edwards is now +4.3 to Dosunmu's +2.2. Chosen on
  the even seasons (margin MAE 9.735 → 9.707; season-level on-court
  plus-minus 9.723), and the odd seasons agree (9.586 → 9.561). Fitting
  team net rating on team box rates instead over-credited rebounding bigs.
- **Published ratings don't beat ours.** Tested against Basketball-
  Reference BPM (`players.py bpm` matches its players to ESPN ids by name,
  99.6% of minutes), using only each season's PRIOR-year BPM so nothing
  leaks from the future:

  | player ratings | even (fit) MAE | odd MAE | odd vs close |
  |---|---|---|---|
  | ours (box value, in season) | 9.707 | 9.561 | 10.280 |
  | last season's BPM only | 9.738 | 9.584 | 10.309 |
  | ours, shrunk toward last season's BPM | 9.707 | 9.560 | 10.278 |

  Last season's BPM alone is worse: it can't see this season (injuries,
  development, new roles). As a starting point for ours it adds nothing.
  Ours stays the default; `PlayerRatings(..., source="bpm" | "box+bpm")`
  runs the others.
- **Player ratings** average a player's game values over the last two
  seasons (365-day half-life, minutes-weighted), shrunk by 400 minutes
  toward the level of new players (2.5 points below league average).
  Projected minutes are a 10-day-half-life average of recent games played.
- **Availability adjustment:** the minutes-weighted strength of the
  players who play, at their projected minutes, minus the team's baseline
  (the strength of the lineups it has actually used, weighted like the
  team ratings). Converted to points via possessions and calibrated: the
  fit keeps 0.82 of it. Current top ratings: Wembanyama, Jokić, Dončić,
  Gilgeous-Alexander, Giannis.
- **Upcoming games** use the team's current rotation (players whose latest
  game in the last 45 days was for that team), each weighted by his chance
  of playing from ESPN's injury report: Out or suspended 0, and for
  day-to-day players the note decides (doubtful 0.25, questionable 0.5,
  probable 0.9, available 1; 0.5 if the note doesn't say). Missing minutes
  go to the rest of the rotation in proportion. The output shows each
  side's injury cost in points (the same game with everyone healthy, minus
  this one), the current ESPN line, and the edge.
- **Fit on even seasons, test on odd ones**, as in the NFL model: the
  calibration and every tuned setting use even seasons only, scored on
  margin accuracy. Teams are keyed by ESPN team ID, so relocations
  (Seattle → Oklahoma City, New Jersey → Brooklyn) keep their history.

## Results

Regular season, odd (out-of-sample) seasons 2017–2025, 6,000 games:

| | margin MAE | total MAE |
|---|---|---|
| closing line | 10.13 | 14.21 |
| NBA-lite, team only | 10.46 | 14.68 |
| NBA-lite + availability | 10.28 | 14.61 |

Over all odd seasons 2003–2025 (14,570 games, vs results only) the player
layer cuts margin error from 9.71 to 9.56.

- **Against the spread:** 2972-2957 (50.1%, 95% CI 48.9–51.4%), no better
  at bigger disagreements (49.3% at 3–5 points, 49.6% at 5+). Team only was
  51.2%.
- **Combined with the close:** regressing results on close + (model −
  close) gives the model a weight of +0.13 (t = 1.8), up from +0.05 (t =
  0.8) without players. Suggestive, not significant, and too small to bet:
  it moves a line by about 0.3 points at a 2-point disagreement.
- **One season can mislead.** On 2024-25 alone, before the other seasons
  were loaded, that weight was +0.32 (t = 2.9). Over five test seasons it
  disappeared.
- **Consistent in and out of sample:** the even fit seasons show the same
  gap to the close (+0.16 with players), so this isn't overfitting.
- **This season (2026-27) so far:** 303 games, margin gap +0.10, total gap
  +1.01.
- **Tuning:** a 120-day half-life beat 25–80 and 180–270 days.

## Caveats and next steps

- **Lines from 2025 on come from one book** (ESPN BET). Earlier seasons are
  medians over 10–15 books.
- **Garbage time isn't removed** yet. That needs play-by-play, which
  sportsdataverse has from 2002.
- **The backtest knows who played.** "Available" means the players who
  actually played, which the close also knew at tip-off, so the test is
  fair to the line but says nothing about beating news. The injury-report
  path (`upcoming`) has no backtest: ESPN's feed only shows the current
  report. Each run saves a snapshot, so a season of them plus opening
  lines would let us test betting on news before the line moves.
- **The report describes the next game.** For a team's second game in the
  window, the same statuses are reused.
- **A player back from a long absence** (no game in 45 days) isn't in the
  rotation until he plays again.
- **Player value is box-only.** Defense beyond steals, blocks and rebounds
  is invisible beyond what on/off ties to box stats, so defensive
  specialists (Draymond Green) are still underrated. RAPM from
  play-by-play lineups is the next upgrade.
