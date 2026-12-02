"""
ESPN team box scores -> one row per team per game, on a per-POSSESSION basis.

The NBA analog of nfl_model/drives.py. Possessions are estimated from the
box score (FGA - ORB + TOV + 0.44 x FTA, averaged over both teams, the
standard estimate), so a game has one possession count shared by both sides.

Per team-game:
    poss        possessions (shared with the opponent)
    pts         points scored
    pts_3adj    points with this team's 3-point makes reset to its attempts
                x the league's 3P% from the previous season: opponent 3P%
                is mostly luck, so this strips the luck out of both ends
    efg, tov, orb, ftr   the four factors: effective FG%, turnovers per
                possession, offensive rebound %, free throws per FGA
    rest        days since the team's previous game (0 = back-to-back)

Teams are keyed by ESPN team_id, which follows a franchise through moves
(Seattle -> Oklahoma City, New Jersey -> Brooklyn). Seasons are named by the
year they end in (2025 = 2024-25).

    python3 games.py fetch 2002-2027    box scores + schedules (sportsdataverse)
    python3 games.py build              writes data/team_games.csv
"""

import os
import subprocess
import sys

import numpy as np
import pandas as pd

RAW = "data/raw"
OUT = "data/team_games.csv"
RELEASES = "https://github.com/sportsdataverse/sportsdataverse-data/releases/download"
GAME_TYPES = [2, 3, 5]          # regular season, playoffs, play-in
BOX = ["game_id", "season", "season_type", "game_date", "team_id",
       "team_abbreviation", "team_home_away", "team_score", "opponent_team_id",
       "opponent_team_score", "field_goals_made", "field_goals_attempted",
       "three_point_field_goals_made", "three_point_field_goals_attempted",
       "free_throws_made", "free_throws_attempted", "offensive_rebounds",
       "defensive_rebounds", "turnovers", "team_turnovers"]


def fetch(seasons):
    os.makedirs(RAW, exist_ok=True)
    for y in seasons:
        for tag, name in [("espn_nba_team_boxscores", f"team_box_{y}.csv"),
                          ("espn_nba_schedules", f"nba_schedule_{y}.csv")]:
            subprocess.run(["curl", "-sSLf", "-o", os.path.join(RAW, name),
                            f"{RELEASES}/{tag}/{name}"], check=True)
        print(f"fetched {y}")


def season_games(y):
    b = pd.read_csv(os.path.join(RAW, f"team_box_{y}.csv"), usecols=BOX,
                    low_memory=False)
    b = b[b.season_type.isin(GAME_TYPES)].drop_duplicates(["game_id", "team_id"])
    # ESPN's turnover fields vary by season: before 2013 team_turnovers repeats
    # the player total (so total_turnovers double-counts), and 2018 has no
    # total. Player turnovers, plus team turnovers only where they're genuine.
    real_team = b.team_turnovers.notna() & (b.team_turnovers < b.turnovers)
    b["total_turnovers"] = b.turnovers + np.where(real_team, b.team_turnovers, 0)
    s = pd.read_csv(os.path.join(RAW, f"nba_schedule_{y}.csv"),
                    usecols=["id", "neutral_site"], low_memory=False)
    b = b.join(s.set_index("id").neutral_site, on="game_id")
    # both sides of every game: the opponent's box for ORB% and possessions
    o = b.set_index(["game_id", "team_id"])
    opp = o.reindex(list(zip(b.game_id, b.opponent_team_id)))
    opp.index = b.index
    keep = opp.field_goals_attempted.notna()
    b, opp = b[keep], opp[keep]

    def poss_est(x):
        return (x.field_goals_attempted - x.offensive_rebounds
                + x.total_turnovers + 0.44 * x.free_throws_attempted)

    t = pd.DataFrame({
        "game_id": b.game_id, "season": b.season, "season_type": b.season_type,
        "game_date": pd.to_datetime(b.game_date), "team": b.team_id,
        "opp": b.opponent_team_id, "abbr": b.team_abbreviation,
        "home": (b.team_home_away == "home").astype(int),
        "neutral": b.neutral_site.fillna(False).astype(int),
        "pts": b.team_score, "opp_pts": b.opponent_team_score,
        "poss": (poss_est(b) + poss_est(opp)) / 2,
        "fgm": b.field_goals_made, "fga": b.field_goals_attempted,
        "fg3m": b.three_point_field_goals_made,
        "fg3a": b.three_point_field_goals_attempted,
        "ftm": b.free_throws_made, "fta": b.free_throws_attempted,
        "orb": b.offensive_rebounds, "opp_drb": opp.defensive_rebounds,
        "tov": b.total_turnovers,
    })
    t["home"] = np.where(t.neutral == 1, 0, t.home)
    return t[(t.poss > 50) & (t.fga > 0)]


def build(seasons):
    t = pd.concat([season_games(y) for y in seasons], ignore_index=True)
    t = t.sort_values(["team", "game_date"])
    t["rest"] = (t.game_date - t.groupby("team").game_date.shift()).dt.days - 1
    t["rest"] = t.rest.where(t.rest.between(0, 10))      # first game / long breaks
    lg3 = t.groupby("season").apply(lambda x: x.fg3m.sum() / x.fg3a.sum())
    prior3 = lg3.shift().fillna(lg3)          # previous season's league 3P%
    t["pts_3adj"] = t.pts - 3 * (t.fg3m - t.fg3a * t.season.map(prior3))
    t["efg"] = (t.fgm + 0.5 * t.fg3m) / t.fga
    t["tov_rate"] = t.tov / t.poss
    t["orb_rate"] = t.orb / (t.orb + t.opp_drb)
    t["ftr"] = t.ftm / t.fga
    t = t.sort_values(["game_date", "game_id", "home"]).reset_index(drop=True)
    t.to_csv(OUT, index=False)
    print(t.groupby("season").agg(games=("game_id", "nunique"),
                                  pace=("poss", "mean"),
                                  ortg=("pts", lambda x: 100 * x.sum() / t.loc[x.index, "poss"].sum()))
          .round(1).to_string())
    print(f"wrote {OUT}: {len(t)} team-games")


def parse_years(s):
    a, _, b = s.partition("-")
    return list(range(int(a), int(b or a) + 1))


if __name__ == "__main__":
    if sys.argv[1:2] == ["fetch"]:
        fetch(parse_years(sys.argv[2]))
    elif sys.argv[1:2] == ["build"]:
        have = sorted(int(f[9:13]) for f in os.listdir(RAW) if f.startswith("team_box_"))
        build(have)
    else:
        raise SystemExit(__doc__)
