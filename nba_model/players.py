"""
Player ratings and availability: the NBA analog of nfl_model/qbert.py, for
the whole rotation instead of one quarterback.

Player value (a box-score plus-minus, built like BPM):
    Each player-season's on/off plus-minus per 100 possessions (on-court
    net rating minus the team's net rating with him off) is regressed on
    his box rates per 100 on-court possessions (points, shots, free throws,
    threes, rebounds, assists, steals, blocks, turnovers, fouls), on EVEN
    seasons only (see fit_weights). A player's value in a game is the
    plus-minus his box line implies. (Fitting team net rating on team box
    rates instead over-credits individual rebounds: a defensive rebound one
    player takes would mostly have gone to a teammate.)

Player rating at any date: recency-weighted (PLAYER_HALF_LIFE days) and
minutes-weighted average of his game values, shrunk toward the league's
new-player level with PLAYER_PRIOR_MIN minutes of prior.

Projected minutes: recency-weighted (MINUTES_HALF_LIFE days) average of his
minutes in games he played, over the last MINUTES_WINDOW days.

Availability adjustment for a team in a game:
    strength(players available, at projected minutes, rescaled to 240)
  - baseline (the minutes-weighted strength of the lineups the team has
    actually used lately, weighted like the team ratings)
in points per 100 possessions. In the backtest "available" means the
players who played in that game, which the closing line also knew at tip.
For upcoming games it's the team's current rotation, each player weighted
by his chance of playing on the injury report (injuries.py).

    python3 players.py fetch 2002-2027    player box scores (sportsdataverse)
    python3 players.py build              data/raw/player_games.csv.gz + weights
    python3 players.py bpm                data/player_bpm.csv (Basketball-Reference
                                          BPM by ESPN id, for source="bpm")
"""

import os
import re
import subprocess
import unicodedata
import sys

import numpy as np
import pandas as pd

RAW = "data/raw"
OUT = os.path.join(RAW, "player_games.csv.gz")
WEIGHTS = "data/player_value_weights.csv"
RELEASES = "https://github.com/sportsdataverse/sportsdataverse-data/releases/download"
GAME_TYPES = [2, 3, 5]
LAST_DONE = 2026

PLAYER_HALF_LIFE = 365.0    # days of clock
PLAYER_PRIOR_MIN = 400.0    # minutes of shrinkage toward the new-player level
MINUTES_HALF_LIFE = 10.0    # days
MINUTES_WINDOW = 45         # days
DEFAULT_MINUTES = 12.0      # for a player with no recent games
LOOKBACK = 2                # seasons of player history per fit
VALUE_TARGET = "onoff"      # what box value is fit to: "onoff" or "on" (on-court +/-)
SEASON_MIN = 500            # minutes for a player-season to enter the weight fit

# Published ratings: Basketball-Reference's BPM, via the sumitrodatta
# bball-reference-datasets mirror. Only each season's PRIOR-year BPM is used.
BBREF = os.path.join(RAW, "bbref_advanced.csv")
BBREF_URL = ("https://raw.githubusercontent.com/sumitrodatta/"
             "bball-reference-datasets/master/Data/Advanced.csv")
BPM_OUT = "data/player_bpm.csv"
BPM_PRIOR_MIN = 500.0       # minutes of shrinkage for last season's BPM

STATS = ["pts", "fga", "fta", "fg3m", "orb", "drb", "ast", "stl", "blk",
         "tov", "pf"]
COLS = {"game_id": "game_id", "season": "season", "season_type": "season_type",
        "game_date": "game_date", "athlete_id": "player",
        "athlete_display_name": "name", "team_id": "team", "minutes": "min",
        "points": "pts", "field_goals_attempted": "fga",
        "free_throws_attempted": "fta", "three_point_field_goals_made": "fg3m",
        "offensive_rebounds": "orb", "defensive_rebounds": "drb",
        "assists": "ast", "steals": "stl", "blocks": "blk",
        "turnovers": "tov", "fouls": "pf", "plus_minus": "pm", "did_not_play": "dnp",
        "reason": "reason"}


def fetch(seasons):
    os.makedirs(RAW, exist_ok=True)
    for y in seasons:
        name = f"player_box_{y}.csv"
        subprocess.run(["curl", "-sSLf", "-o", os.path.join(RAW, name),
                        f"{RELEASES}/espn_nba_player_boxscores/{name}"], check=True)
        print(f"fetched {y}")


def build():
    have = sorted(int(f[11:15]) for f in os.listdir(RAW) if f.startswith("player_box_"))
    parts = []
    for y in have:
        p = pd.read_csv(os.path.join(RAW, f"player_box_{y}.csv"),
                        usecols=lambda c: c in COLS, low_memory=False).rename(columns=COLS)
        for c in COLS.values():
            if c not in p:
                p[c] = np.nan                 # older seasons lack e.g. `reason`
        p = p[p.season_type.isin(GAME_TYPES)]
        for c in ["min", "pm"] + STATS:            # some seasons store "+5" as text
            p[c] = pd.to_numeric(p[c].astype(str).str.replace("+", "", regex=False),
                                 errors="coerce")
        p["min"] = p["min"].fillna(0)
        parts.append(p)
    p = pd.concat(parts, ignore_index=True).drop_duplicates(["game_id", "player"])
    tg = pd.read_csv("data/team_games.csv", usecols=["game_id", "team", "poss", "pts", "opp_pts"])
    p = p.merge(tg[["game_id", "team", "poss"]], on=["game_id", "team"], how="inner")
    p["played"] = p["min"] > 0
    p["team_min"] = p.groupby(["game_id", "team"])["min"].transform("sum")
    on_poss = p.poss * 5 * p["min"] / p.team_min          # possessions on court
    on_poss = on_poss.where(on_poss > 0)
    rates = p[STATS].values * 100 / on_poss.values[:, None]
    margin = p[["game_id", "team"]].merge(
        tg.assign(m=tg.pts - tg.opp_pts)[["game_id", "team", "m"]],
        on=["game_id", "team"], how="left").m.values
    w, b0 = fit_weights(p.assign(on_poss=on_poss, margin=margin))
    p["value"] = rates @ w.values + b0
    p.loc[~p.played, "value"] = np.nan
    p.to_csv(OUT, index=False)
    print(f"wrote {OUT}: {len(p)} player-games, {p.played.sum()} played")


def fit_weights(p, target=None):
    """On/off plus-minus per 100 ~ box rates per 100, one row per player,
    team and season (SEASON_MIN+ minutes), even seasons only.

    Player-seasons, not player-games: a single game's box rates are mostly
    noise, which pulls every weight toward zero (errors in the inputs) and
    flattens stars toward role players. On/off (on-court net per 100 minus
    the team's net per 100 with him off) rather than raw on-court
    plus-minus, so a player isn't credited for his teammates."""
    target = target or VALUE_TARGET
    q = p[p.played & p.pm.notna() & p.on_poss.notna()].copy()
    q["off_poss"] = q.poss - q.on_poss
    q["off_pm"] = q.margin - q.pm
    a = q.groupby(["player", "team", "season"])[
        STATS + ["min", "on_poss", "off_poss", "pm", "off_pm"]].sum()
    a = a[(a["min"] >= SEASON_MIN) & (a.index.get_level_values("season") % 2 == 0)
          & (a.index.get_level_values("season") <= LAST_DONE)]
    R = a[STATS].values * 100 / a.on_poss.values[:, None]
    on = 100 * a.pm / a.on_poss
    if target == "onoff":
        off_poss = a.off_poss.clip(lower=50)
        y = on - 100 * a.off_pm / off_poss
        wt = 1 / (1 / a.on_poss + 1 / off_poss)       # inverse variance
    else:
        y, wt = on, a["min"]
    X = np.column_stack([R, np.ones(len(R))])
    sw = np.sqrt(wt.values)
    b = np.linalg.lstsq(X * sw[:, None], y.values * sw, rcond=None)[0]
    w = pd.Series(b[:-1], index=STATS)
    pd.DataFrame({"stat": STATS + ["intercept"], "weight": b}).to_csv(WEIGHTS, index=False)
    print(f"player value weights ({target}, {len(a)} player-seasons; "
          "per unit per 100 on-court possessions):")
    print(w.round(3).to_string(), f"\nintercept {b[-1]:.2f}")
    return w, b[-1]


def _norm(name):
    s = unicodedata.normalize("NFKD", str(name)).encode("ascii", "ignore").decode().lower()
    s = re.sub(r"[.'\-]", "", s)
    s = re.sub(r"\b(jr|sr|ii|iii|iv|v)\b", "", s)
    return re.sub(r"\s+", " ", s).strip()


def build_bpm():
    """Basketball-Reference BPM per player-season, keyed by ESPN player id.
    Players are matched by normalized name within a season (99.6% of
    minutes), then each ESPN id takes the BBRef id it matched most often."""
    if not os.path.exists(BBREF):
        subprocess.run(["curl", "-sSLf", "-o", BBREF, BBREF_URL], check=True)
    a = pd.read_csv(BBREF)
    a = a[a.lg == "NBA"]
    multi = a.team.str.match(r"^(TOT|\dTM)$")       # a traded player's season total
    traded = a[multi].set_index(["season", "player_id"]).index
    a = pd.concat([a[multi], a[~multi & ~a.set_index(["season", "player_id"]).index.isin(traded)]])
    a["key"] = a.player.map(_norm)
    a = a.drop_duplicates(["season", "key"], keep=False)       # same name, same season
    p = pd.read_csv(OUT, usecols=["season", "season_type", "player", "name", "played"])
    e = p[p.played & (p.season_type == 2)].groupby(["season", "player"]).name.last().reset_index()
    e["key"] = e.name.map(_norm)
    m = e.merge(a[["season", "key", "player_id"]], on=["season", "key"])
    ids = m.groupby("player").player_id.agg(lambda x: x.mode().iloc[0])
    out = (ids.rename("player_id").reset_index()
           .merge(a[["player_id", "season", "mp", "bpm"]], on="player_id"))
    out[["player", "season", "player_id", "mp", "bpm"]].to_csv(BPM_OUT, index=False)
    print(f"wrote {BPM_OUT}: {len(out)} player-seasons, {out.player.nunique()} players")


class PlayerRatings:
    """Player ratings, projected minutes and team availability adjustments,
    refitted at any point in time from player-games before it."""

    def __init__(self, team_games, span, half_life_team, source="box"):
        """source: "box" (our box value, the default), "bpm" (last season's
        Basketball-Reference BPM only), or "box+bpm" (our box value, shrunk
        toward last season's BPM instead of the league new-player level)."""
        p = pd.read_csv(OUT, usecols=["game_id", "season", "game_date", "player",
                                      "name", "team", "min", "played", "value"],
                        parse_dates=["game_date"])
        clock = team_games.drop_duplicates("game_id").set_index("game_id").clock
        p["clock"] = p.game_id.map(clock)
        self.p = p.dropna(subset=["clock"])
        self.span = span
        self.hl_team = half_life_team
        self.played = self.p[self.p.played]
        self.names = self.p.groupby("player").name.last()
        self.lineups = self.played.groupby(["game_id", "team"]).player.apply(list).to_dict()
        last = self.played.sort_values("clock").groupby("team").game_id.last()
        self.last_game = last.to_dict()
        self.new_delta = self._new_player_delta()
        self.source = source
        self.default = {}
        if source != "box":
            self._load_bpm()

    def _load_bpm(self):
        b = pd.read_csv(BPM_OUT).dropna(subset=["bpm"])
        self.bpm = {s: g.set_index("player")[["mp", "bpm"]] for s, g in b.groupby("season")}
        # players with no BPM the season before: their level (even seasons)
        new = []
        for s, g in b.groupby("season"):
            if s % 2 == 0 and s <= LAST_DONE and s - 1 in self.bpm:
                n = g[~g.player.isin(self.bpm[s - 1].index)]
                new.append(np.average(n.bpm, weights=n.mp))
        self.bpm_new = float(np.mean(new))
        # BPM -> our box-value scale: our player-season value on BPM (even seasons)
        v = self.played[self.played.value.notna()]
        v = (v.assign(wv=v.value * v["min"]).groupby(["player", "season"])[["wv", "min"]].sum())
        v["value"] = v.wv / v["min"]
        j = v.reset_index().merge(b, on=["player", "season"])
        j = j[(j.season % 2 == 0) & (j.season <= LAST_DONE) & (j.mp >= SEASON_MIN)]
        X = np.column_stack([j.bpm, np.ones(len(j))])
        sw = np.sqrt(j.mp.values)
        self.bpm_scale = np.linalg.lstsq(X * sw[:, None], j.value.values * sw, rcond=None)[0]

    def _prev_bpm(self, now):
        """Last season's BPM, shrunk toward the new-player level."""
        prev = self.bpm.get(int(now // self.span) - 1)
        if prev is None:
            return pd.Series(dtype=float)
        return (prev.mp * prev.bpm + BPM_PRIOR_MIN * self.bpm_new) / (prev.mp + BPM_PRIOR_MIN)

    def _new_player_delta(self):
        """How far below the league level a player's first 500 minutes run,
        minutes-weighted, on even seasons only."""
        q = self.played.sort_values("clock").copy()
        q["cum"] = q.groupby("player")["min"].cumsum() - q["min"]
        q = q[(q.season % 2 == 0) & (q.season <= LAST_DONE) & q.value.notna()]
        lg = q.groupby("season").apply(lambda x: np.average(x.value, weights=x["min"]))
        new = q[q.cum < 500]
        dn = new.groupby("season").apply(lambda x: np.average(x.value, weights=x["min"]))
        return float((dn - lg).mean())

    def fit(self, now):
        q = self.played[(self.played.clock < now)
                        & (self.played.clock >= now - LOOKBACK * self.span)]
        q = q[q.value.notna()]
        age = now - q.clock.values
        w = q["min"].values * np.exp(-age / PLAYER_HALF_LIFE)
        lg = np.average(q.value, weights=w) if len(q) else 0.0
        self.prior = lg + self.new_delta
        agg = pd.DataFrame({"player": q.player.values, "w": w,
                            "wv": w * q.value.values}).groupby("player").sum()
        if self.source == "box":
            self.rating = ((agg.wv + PLAYER_PRIOR_MIN * self.prior)
                           / (agg.w + PLAYER_PRIOR_MIN)).to_dict()
        elif self.source == "bpm":
            self.prior = self.bpm_new
            self.rating = self._prev_bpm(now).to_dict()
        else:   # box+bpm: last season's BPM, on our scale, is the shrinkage target
            a, b = self.bpm_scale
            target = (a * self._prev_bpm(now) + b).reindex(agg.index).fillna(self.prior)
            self.rating = ((agg.wv + PLAYER_PRIOR_MIN * target)
                           / (agg.w + PLAYER_PRIOR_MIN)).to_dict()
            self.default = (a * self._prev_bpm(now) + b).to_dict()
        # projected minutes: recent games played only (DNPs don't lower them)
        r = q[q.clock >= now - MINUTES_WINDOW]
        wm = np.exp(-(now - r.clock.values) / MINUTES_HALF_LIFE)
        m = pd.DataFrame({"player": r.player.values, "w": wm,
                          "wm": wm * r["min"].values}).groupby("player").sum()
        self.minutes = (m.wm / m.w).to_dict()
        # each player's current team: the team of his latest game
        self.team_of = r.sort_values("clock").groupby("player").team.last().to_dict()
        # each team's recent lineups, for the baseline
        tq = self.p[(self.p.clock < now) & (self.p.clock >= now - LOOKBACK * self.span)
                    & self.p.played]
        tq = tq.assign(r=tq.player.map(self.get))
        tq["tm"] = tq.groupby(["game_id", "team"])["min"].transform("sum")
        tq["contrib"] = tq["min"] / tq.tm * tq.r
        g = tq.groupby(["team", "game_id"]).agg(s=("contrib", "sum"), clock=("clock", "first"))
        g["w"] = np.exp(-(now - g.clock) / self.hl_team)
        g["ws"] = g.w * g.s
        b = g.groupby(level=0)[["ws", "w"]].sum()
        self.baseline = (b.ws / b.w).to_dict()

    def get(self, player):
        r = self.rating.get(player)
        return r if r is not None else self.default.get(player, self.prior)

    def strength(self, players):
        """Minutes-weighted rating of `players`: a list (all play) or a dict
        of player -> chance of playing, which scales his projected minutes."""
        if len(players) == 0:
            return np.nan
        prob = players if isinstance(players, dict) else dict.fromkeys(players, 1.0)
        m = np.array([self.minutes.get(x, DEFAULT_MINUTES) * prob[x] for x in prob])
        r = np.array([self.get(x) for x in prob])
        if m.sum() <= 0:
            return np.nan
        return float(np.sum(m * r) / m.sum())

    def rotation(self, team):
        """Players whose latest game (within MINUTES_WINDOW days of the last
        fit) was for `team`."""
        return [x for x, tm in self.team_of.items() if tm == team]

    def projected(self, team, injuries):
        """An upcoming game's expected lineup: the team's rotation, each
        player weighted by his chance of playing from the injury report
        (`injuries`: player -> chance; players not listed play)."""
        return {x: injuries.get(x, 1.0) for x in self.rotation(team)}

    def lineup(self, game_id, team):
        """Players who played for `team` in `game_id`; for a game not yet
        played, the team's most recent lineup (no injury news applied: use
        `projected` for that)."""
        got = self.lineups.get((game_id, team))
        if got is None:
            got = self.lineups.get((self.last_game.get(team), team), [])
        return got

    def adjustment(self, team, players):
        base = self.baseline.get(team)
        s = self.strength(players)
        if base is None or np.isnan(s):
            return 0.0
        return s - base


if __name__ == "__main__":
    if sys.argv[1:2] == ["fetch"]:
        from games import parse_years
        fetch(parse_years(sys.argv[2]))
    elif sys.argv[1:2] == ["build"]:
        build()
    elif sys.argv[1:2] == ["bpm"]:
        build_bpm()
    else:
        raise SystemExit(__doc__)
