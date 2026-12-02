"""
NBA closing lines from ESPN's public odds endpoint, one request per game.

ESPN's schedule files carry no odds, but its core API keeps every book's
line for past games from about the 2015-16 season on. Each game's raw
response is cached under data/raw/odds/<season>/, so a season is only
pulled once; re-running skips games already cached.

    python3 lines.py fetch 2016-2027    pull (slow: ~1,300 requests a season)
    python3 lines.py build              data/lines.csv from the cache

data/lines.csv, one row per game, HOME perspective (negative = home favored):
    spread_close   median closing spread across books (the books' "close"
                   number where ESPN has one, else their last listed spread)
    spread_open    median opening spread, where ESPN has one
    total_close    median closing total
    books          how many books the medians are over
Seasons are named by the year they end in (2025 = 2024-25), as in hoopR.
"""

import json
import os
import sys
import time
import urllib.request
from concurrent.futures import ThreadPoolExecutor

import numpy as np
import pandas as pd

RAW = "data/raw"
ODDS_DIR = os.path.join(RAW, "odds")
OUT = "data/lines.csv"
URL = ("https://sports.core.api.espn.com/v2/sports/basketball/leagues/nba/"
       "events/{id}/competitions/{id}/odds?limit=50")
GAME_TYPES = [2, 3, 5]          # regular season, playoffs, play-in
WORKERS = 4


def schedule(season):
    s = pd.read_csv(os.path.join(RAW, f"nba_schedule_{season}.csv"),
                    usecols=["id", "season_type", "status_type_completed"],
                    low_memory=False)
    return s[s.season_type.isin(GAME_TYPES)]


def _get(game_id, path):
    req = urllib.request.Request(URL.format(id=game_id),
                                 headers={"User-Agent": "fantasy_gpx"})
    for attempt in range(3):
        try:
            body = urllib.request.urlopen(req, timeout=30).read()
            with open(path, "wb") as f:
                f.write(body)
            return True
        except Exception:
            time.sleep(2 * (attempt + 1))
    return False


def fetch(seasons, refresh_open=False):
    """Cache every completed game's odds. refresh_open: also re-pull games
    not yet played (their lines are still moving)."""
    for season in seasons:
        d = os.path.join(ODDS_DIR, str(season))
        os.makedirs(d, exist_ok=True)
        s = schedule(season)
        if not refresh_open:
            s = s[s.status_type_completed.fillna(False).astype(bool)]
        todo = [(g, os.path.join(d, f"{g}.json")) for g in s.id
                if refresh_open or not os.path.exists(os.path.join(d, f"{g}.json"))]
        with ThreadPoolExecutor(WORKERS) as ex:
            ok = sum(ex.map(lambda a: _get(*a), todo))
        print(f"{season}: {len(s)} games, fetched {ok} of {len(todo)} missing")


def _num(x):
    try:
        return float(str(x).replace("+", "")) if x not in (None, "", "OFF") else np.nan
    except ValueError:
        return np.nan


def parse(path):
    items = json.load(open(path)).get("items", [])
    rows = []
    for it in items:
        name = (it.get("provider") or {}).get("name", "")
        if "live" in name.lower():
            continue                       # in-game odds, not a pregame line
        home = it.get("homeTeamOdds") or {}
        close = (home.get("close") or {}).get("pointSpread") or {}
        opn = (home.get("open") or {}).get("pointSpread") or {}
        tot_close = ((it.get("close") or {}).get("total") or {})
        rows.append(dict(
            spread=_num(it.get("spread")),
            spread_close=_num(close.get("american")),
            spread_open=_num(opn.get("american")),
            total=_num(it.get("overUnder")),
            total_close=_num(str(tot_close.get("american", "")).lstrip("ou")),
        ))
    return pd.DataFrame(rows)


def build():
    out = []
    for season in sorted(os.listdir(ODDS_DIR)):
        d = os.path.join(ODDS_DIR, season)
        for f in os.listdir(d):
            p = parse(os.path.join(d, f))
            if p.empty:
                continue
            close = p.spread_close.where(p.spread_close.notna(), p.spread)
            tot = p.total_close.where(p.total_close.notna(), p.total)
            out.append(dict(game_id=int(f[:-5]), season=int(season),
                            spread_close=close.median(),
                            spread_open=p.spread_open.median(),
                            total_close=tot.median(), books=int(close.notna().sum())))
    t = pd.DataFrame(out).dropna(subset=["spread_close"]).sort_values(["season", "game_id"])
    t.to_csv(OUT, index=False)
    print(t.groupby("season").agg(games=("game_id", "size"),
                                  books=("books", "median")).to_string())
    print(f"wrote {OUT}: {len(t)} games")


def parse_years(s):
    a, _, b = s.partition("-")
    return list(range(int(a), int(b or a) + 1))


if __name__ == "__main__":
    if sys.argv[1:2] == ["fetch"]:
        fetch(parse_years(sys.argv[2]), refresh_open="--open" in sys.argv)
    elif sys.argv[1:2] == ["build"]:
        build()
    else:
        raise SystemExit(__doc__)
