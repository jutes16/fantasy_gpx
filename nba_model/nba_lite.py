"""
NBA-lite: possession-based team ratings, walked forward with no look-ahead.

The NBA version of nfl_model/elway_lite.py (see games.py for the inputs),
with a player-availability layer (players.py) and, for games not yet played,
ESPN's injury report (injuries.py).

Ratings (each opponent-adjusted, an offense and a defense number per team,
refitted every game day from games already played):
    ortg      points per 100 possessions
    ortg3     the same with 3-point shooting luck removed (games.py)
    efg, tov_rate, orb_rate, ftr    the four factors
    pace      possessions per game (one rating per team, both sides)

Each rating is a weighted ridge regression on team-games:
    value = league + off[team] + def[opp] + home
weighted by exp(-age / HALF_LIFE), age in days of season played plus
OFFSEASON days for every summer in between. RIDGE_GAMES is the shrinkage
toward league average, in games.

Ratings become a margin and a total through a linear calibration, which
also carries home court and rest (back-to-backs). The calibration and every
hyperparameter are fitted on EVEN seasons only (seasons are named by the
year they end in), on margin accuracy; ODD seasons are the out-of-sample
test. ESPN closing lines (lines.py) start in 2016, so the test against the
close covers odd seasons 2017-2025.

    python3 nba_lite.py              backtest (writes the calibration)
    python3 nba_lite.py upcoming [DAYS] [DATE]   predictions for unplayed
                                     games, with today's injury report
    python3 nba_lite.py tune         hyperparameter grid (even seasons)
"""

import itertools
import json
import os
import sys

import numpy as np
import pandas as pd

GAMES = "data/team_games.csv"
LINES = "data/lines.csv"
OUT = "data/nba_lite_preds.csv"
COEFS = "data/nba_lite_coefs.json"          # calibration, written by the backtest
UPCOMING = "data/nba_upcoming.csv"
SCHEDULE = "data/raw/nba_schedule_{}.csv"
LIVE_ODDS = "data/raw/odds_live"

HALF_LIFE = 120.0    # days
OFFSEASON = 0.0      # extra days of age per summer (tuned: none helps)
RIDGE_GAMES = 6.0    # shrinkage, in games of league average
LOOKBACK = 2         # seasons of history fed to each fit
SEASON_DAYS = 340    # longest season on the clock (2019-20 ran to October)
SPAN = SEASON_DAYS + OFFSEASON
FIRST = 2003         # first season predicted (2002 is burn-in)
LAST_DONE = 2026     # last completed season

CHANNELS = {
    # name: (numerator, denominator, scale)
    "ortg": ("pts", "poss", 100.0),
    "ortg3": ("pts_3adj", "poss", 100.0),
    "efg": ("efg", None, 1.0),
    "tov_rate": ("tov_rate", None, 1.0),
    "orb_rate": ("orb_rate", None, 1.0),
    "ftr": ("ftr", None, 1.0),
}


def is_fit(season):
    """Even completed seasons fit; odd seasons test."""
    return (season % 2 == 0) & (season <= LAST_DONE)


def is_test(season):
    return (season % 2 == 1) & (season <= LAST_DONE)


def load():
    t = pd.read_csv(GAMES, parse_dates=["game_date"])
    start = t.groupby("season").game_date.transform("min")
    t["clock"] = t.season * SPAN + (t.game_date - start).dt.days
    return t


def games_table(t):
    """One row per game, home side first (the lower-listed side at neutral sites)."""
    h = t.sort_values(["game_id", "home"], ascending=[True, False]).groupby("game_id").first()
    a = t.sort_values(["game_id", "home"], ascending=[True, False]).groupby("game_id").last()
    g = pd.DataFrame({
        "season": h.season, "season_type": h.season_type, "game_date": h.game_date,
        "clock": h.clock, "home": h.team, "away": a.team, "home_abbr": h.abbr,
        "away_abbr": a.abbr, "neutral": h.neutral, "result": h.pts - a.pts,
        "total": h.pts + a.pts, "h_rest": h.rest, "a_rest": a.rest,
    }).reset_index()
    if os.path.exists(LINES):
        lines = pd.read_csv(LINES).set_index("game_id")
        g = g.join(lines[["spread_close", "total_close"]], on="game_id")
        # lines are home-perspective (negative = home favored); flip to an
        # expected home margin, the same sign as `result`
        g["spread_line"] = -g.spread_close
    return g


def fit(rows, y, teams, shrink, half_life, now, opp_side=True):
    k = len(teams)
    X = np.zeros((len(rows), 2 * k + 2))
    X[np.arange(len(rows)), rows.team.map(teams).values] = 1
    if opp_side:
        X[np.arange(len(rows)), k + rows.opp.map(teams).values] = 1
    X[:, 2 * k] = rows.home.values
    X[:, -1] = 1.0
    w = np.exp(-(now - rows.clock.values) / half_life)
    pen = np.full(2 * k + 2, shrink)
    pen[2 * k:] = 0.0
    A = (X * w[:, None]).T @ X + np.diag(pen)
    beta = np.linalg.solve(A, (X * w[:, None]).T @ y)
    return beta[-1], beta[:k], beta[k:2 * k]


def ratings(t, now, half_life=HALF_LIFE, ridge=RIDGE_GAMES):
    past = t[(t.clock < now) & (t.clock >= now - (LOOKBACK + 1) * SPAN)]
    teams = {tm: i for i, tm in enumerate(sorted(past.team.unique()))}
    r = {"teams": teams}
    for name, (num, den, scale) in CHANNELS.items():
        y = (past[num] / past[den] if den else past[num]).values * scale
        r[name] = fit(past, y, teams, ridge, half_life, now)
    mu, a, b = fit(past, past.poss.values, teams, ridge, half_life, now)
    r["pace"] = (mu, (a + b) / 2)
    return r


def features(r, home, away):
    ti = r["teams"]
    h, a = ti.get(home), ti.get(away)

    def exp(ch, off, dfn):
        mu, o, d = r[ch]
        return mu + (o[off] if off is not None else 0) + (d[dfn] if dfn is not None else 0)

    mu_p, p = r["pace"]
    poss = mu_p + (p[h] if h is not None else 0) + (p[a] if a is not None else 0)
    f = {"poss": poss}
    for ch in CHANNELS:
        eh, ea = exp(ch, h, a), exp(ch, a, h)
        per = poss / 100 if ch.startswith("ortg") else 1.0
        f[f"d_{ch}"] = (eh - ea) * per
        f[f"s_{ch}"] = (eh + ea) * per
    return f


def walk_forward(t, g, half_life=HALF_LIFE, ridge=RIDGE_GAMES, last=None,
                 players=None):
    out = []
    g = g[g.season >= FIRST]
    if last:
        g = g[g.season <= last]
    for now, day in g.groupby("clock"):
        r = ratings(t, now, half_life, ridge)
        if players is not None:
            players.fit(now)
        for x in day.itertuples():
            f = features(r, x.home, x.away)
            f["game_id"] = x.game_id
            if players is not None:
                f.update(availability(players, x, f["poss"]))
            out.append(f)
    f = pd.DataFrame(out).merge(g, on="game_id")
    f["homefield"] = 1 - f.neutral
    f["h_b2b"] = (f.h_rest == 0).astype(int)
    f["a_b2b"] = (f.a_rest == 0).astype(int)
    return f


def availability(players, x, poss):
    """Who suits up vs the lineups the team ratings were earned with, in points
    (player ratings are per-player +/- per 100; five players share the floor)."""
    adj_h = players.adjustment(x.home, players.lineup(x.game_id, x.home))
    adj_a = players.adjustment(x.away, players.lineup(x.game_id, x.away))
    k = 5 * poss / 100
    return {"h_avail": adj_h * k, "a_avail": adj_a * k,
            "d_avail": (adj_h - adj_a) * k, "s_avail": (adj_h + adj_a) * k}


MARGIN_X = ["d_ortg", "d_ortg3", "d_efg", "d_tov_rate", "d_orb_rate", "d_ftr",
            "homefield", "h_b2b", "a_b2b"]
TOTAL_X = ["s_ortg", "s_ortg3", "poss", "h_b2b", "a_b2b"]
AVAIL_MARGIN_X = ["d_avail"]
AVAIL_TOTAL_X = ["s_avail"]


def calibrate(f, margin_x=MARGIN_X, total_x=TOTAL_X):
    """Margin (no intercept: home court is the homefield term) and total,
    from one fit on the even seasons."""
    f = f.copy()
    tr = f[is_fit(f.season)].dropna(subset=["result"])
    bm = np.linalg.lstsq(tr[margin_x].values, tr.result.values, rcond=None)[0]
    f["model_margin"] = f[margin_x].values @ bm
    Xt = np.column_stack([tr[total_x].values, np.ones(len(tr))])
    bt = np.linalg.lstsq(Xt, tr.total.values, rcond=None)[0]
    f["model_total"] = np.column_stack([f[total_x].values, np.ones(len(f))]) @ bt
    return f, {"margin": dict(zip(margin_x, bm.tolist())),
               "total": dict(zip(total_x + ["intercept"], bt.tolist()))}


def wilson(w, n):
    if n == 0:
        return (np.nan, np.nan, np.nan)
    z = 1.959963985
    p = w / n
    den = 1 + z**2 / n
    c = (p + z**2 / (2 * n)) / den
    h = z * np.sqrt(p * (1 - p) / n + z**2 / (4 * n**2)) / den
    return (p, c - h, c + h)


def report(d, label):
    if d.empty:
        return
    print(f"\n{label}: {len(d)} games")
    print(f"  margin MAE   model {(d.result - d.model_margin).abs().mean():6.3f}", end="")
    if "spread_line" in d and d.spread_line.notna().all():
        dc = (d.result - d.spread_line).abs().mean()
        print(f"   close {dc:6.3f}   gap {(d.result - d.model_margin).abs().mean() - dc:+.3f}")
        tm = (d.total - d.model_total).abs().mean()
        tc = (d.total - d.total_close).abs().mean()
        print(f"  total  MAE   model {tm:6.3f}   close {tc:6.3f}   gap {tm - tc:+.3f}")
    else:
        print(f"\n  total  MAE   model {(d.total - d.model_total).abs().mean():6.3f}")


def ats_table(d):
    dis = d.model_margin - d.spread_line
    cov = d.result - d.spread_line
    keep = cov != 0
    won = np.sign(dis) == np.sign(cov)
    bands = pd.cut(dis.abs(), [0, 1, 2, 3, 5, 99],
                   labels=["0-1pt", "1-2pt", "2-3pt", "3-5pt", "5+pt"])
    rows = []
    for b in list(bands.cat.categories) + ["ALL"]:
        m = keep & ((bands == b) if b != "ALL" else True)
        p, lo, hi = wilson(won[m].sum(), m.sum())
        rows.append(dict(disagree=b, games=int(m.sum()), wins=int(won[m].sum()),
                         win_rate=round(p, 4), ci_lo=round(lo, 4), ci_hi=round(hi, 4)))
    print("\n  ATS of the model's side, by disagreement with the close:")
    print(pd.DataFrame(rows).to_string(index=False))


def blend(d):
    X = np.column_stack([d.spread_line, d.model_margin - d.spread_line, np.ones(len(d))])
    b = np.linalg.lstsq(X, d.result, rcond=None)[0]
    res = d.result - X @ b
    se = np.sqrt(res.var() * np.linalg.inv(X.T @ X).diagonal())
    print(f"\n  result ~ close + w*(model - close):  w = {b[1]:+.3f} "
          f"(se {se[1]:.3f}, t {b[1] / se[1]:+.2f})")


def fit_mae(f, margin_x=MARGIN_X):
    c, _ = calibrate(f, margin_x)
    d = c[is_fit(c.season) & (c.season_type == 2)]
    return round((d.result - d.model_margin).abs().mean(), 3)


def tune():
    """Half-life and off-season decay first, then shrinkage at the best pair."""
    global OFFSEASON, SPAN
    rows = []
    for off, hl in itertools.product([0, 60, 150], [25, 45, 80]):
        OFFSEASON, SPAN = off, SEASON_DAYS + off
        t = load()
        rows.append(dict(offseason=off, half_life=hl, ridge_games=RIDGE_GAMES,
                         mae=fit_mae(walk_forward(t, games_table(t), hl))))
        print(rows[-1], flush=True)
    best = min(rows, key=lambda r: r["mae"])
    OFFSEASON, SPAN = best["offseason"], SEASON_DAYS + best["offseason"]
    t = load()
    for rg in [3, 12]:
        rows.append(dict(offseason=OFFSEASON, half_life=best["half_life"],
                         ridge_games=rg,
                         mae=fit_mae(walk_forward(t, games_table(t), best["half_life"], rg))))
        print(rows[-1], flush=True)
    print(pd.DataFrame(rows).sort_values("mae").to_string(index=False))


def layer_table(raw):
    """Team-only vs team + availability, same calibration seasons and tests."""
    print("\nmargin/total MAE, regular season, odd (out-of-sample) seasons")
    print(f"  {'layers':22s} {'vs actual 2003-25':>18s} {'vs actual, lined':>17s} {'total, lined':>13s}")
    for name, mx, tx in [("team", MARGIN_X, TOTAL_X),
                         ("team + availability", MARGIN_X + AVAIL_MARGIN_X,
                          TOTAL_X + AVAIL_TOTAL_X)]:
        c, _ = calibrate(raw, mx, tx)
        d = c[is_test(c.season) & (c.season_type == 2)].dropna(subset=["result"])
        dl = d.dropna(subset=["spread_line", "total_close"])
        print(f"  {name:22s} {(d.result - d.model_margin).abs().mean():18.3f} "
              f"{(dl.result - dl.model_margin).abs().mean():17.3f} "
              f"{(dl.total - dl.model_total).abs().mean():13.3f}")
    print(f"  {'closing line':22s} {'':18s} {(dl.result - dl.spread_line).abs().mean():17.3f} "
          f"{(dl.total - dl.total_close).abs().mean():13.3f}")


def main():
    from players import PlayerRatings
    t = load()
    g = games_table(t)
    raw = walk_forward(t, g, players=PlayerRatings(t, SPAN, HALF_LIFE))
    layer_table(raw)
    f, coefs = calibrate(raw, MARGIN_X + AVAIL_MARGIN_X, TOTAL_X + AVAIL_TOTAL_X)
    f.to_csv(OUT, index=False)
    with open(COEFS, "w") as fh:
        json.dump(coefs, fh, indent=1)
    print("margin calibration (even seasons):")
    print({k: round(float(v), 3) for k, v in coefs["margin"].items()})

    reg = f[f.season_type == 2].dropna(subset=["result"])
    print("\nfull model (team + availability) from here on")
    report(reg[is_fit(reg.season)], "fit: even seasons 2004-2026, vs actual")
    report(reg[is_test(reg.season)], "OUT OF SAMPLE: odd seasons 2003-2025, vs actual")
    if "spread_line" in reg:
        d = reg[is_test(reg.season)].dropna(subset=["spread_line", "total_close"])
        report(d, "OUT OF SAMPLE vs the close: odd seasons with ESPN lines")
        ats_table(d)
        blend(d)
        e = reg[is_fit(reg.season)].dropna(subset=["spread_line", "total_close"])
        report(e, "fit seasons with ESPN lines (in sample)")
        cur = reg[reg.season > LAST_DONE].dropna(subset=["spread_line", "total_close"])
        if len(cur):
            report(cur, f"{LAST_DONE + 1} so far")
    print(f"\nwrote {OUT}")


def upcoming_games(t, start, days):
    """Unplayed games from the schedule, start .. start + days (US Eastern dates)."""
    season = LAST_DONE + 1
    s = pd.read_csv(SCHEDULE.format(season), low_memory=False,
                    usecols=["id", "date", "season_type", "neutral_site",
                             "status_type_completed", "home_id", "away_id",
                             "home_abbreviation", "away_abbreviation"])
    s = s[s.season_type.isin([2, 3, 5])
          & ~s.status_type_completed.fillna(False).astype(bool)
          & ~s.id.isin(t.game_id)]
    s["game_date"] = (pd.to_datetime(s.date, utc=True).dt.tz_convert("US/Eastern")
                      .dt.tz_localize(None).dt.normalize())
    s = s[(s.game_date >= start) & (s.game_date < start + pd.Timedelta(days=days))]
    season_start = t[t.season == season].game_date.min()
    g = pd.DataFrame({
        "game_id": s.id.values, "season": season, "game_date": s.game_date.values,
        "home": s.home_id.astype(int).values, "away": s.away_id.astype(int).values,
        "home_abbr": s.home_abbreviation.values, "away_abbr": s.away_abbreviation.values,
        "neutral": s.neutral_site.fillna(False).astype(int).values})
    g["clock"] = season * SPAN + (g.game_date - season_start).dt.days
    # rest: days since each team's previous game, played or scheduled here
    last = t.groupby("team").game_date.max()
    for side in ["home", "away"]:
        prev = []
        for x in g.itertuples():
            earlier = g[(g.game_date < x.game_date)
                        & ((g.home == getattr(x, side)) | (g.away == getattr(x, side)))]
            d = earlier.game_date.max() if len(earlier) else last.get(getattr(x, side))
            prev.append((x.game_date - d).days - 1 if pd.notna(d) else np.nan)
        g[f"{side[0]}_rest"] = prev
    return g.sort_values(["game_date", "game_id"]).reset_index(drop=True)


def current_lines(game_ids):
    """ESPN's current spread and total for games not yet played (not cached:
    they move until tip-off)."""
    from lines import _get, parse
    os.makedirs(LIVE_ODDS, exist_ok=True)
    out = {}
    for gid in game_ids:
        path = os.path.join(LIVE_ODDS, f"{gid}.json")
        if _get(gid, path):
            p = parse(path)
            if not p.empty:
                out[gid] = (-p.spread.median(), p.total.median())   # home margin
    return out


def upcoming(days=2, start=None):
    """Predict unplayed games with today's injury report. Uses the
    calibration the backtest saved (run the backtest after a data refresh
    that crosses into a new season)."""
    import injuries
    from players import PlayerRatings
    with open(COEFS) as fh:
        coefs = json.load(fh)
    t = load()
    start = (pd.Timestamp(start) if start else
             pd.Timestamp.now(tz="US/Eastern").tz_localize(None).normalize())
    g = upcoming_games(t, start, days)
    if g.empty:
        print(f"no unplayed games from {start.date()} for {days} days")
        return
    now = g.clock.min()
    r = ratings(t, now)
    P = PlayerRatings(t, SPAN, HALF_LIFE)
    P.fit(now)
    report_ = injuries.load()
    prob = dict(zip(report_.player, report_.play_prob))
    lines = current_lines(g.game_id)

    rows = []
    for x in g.itertuples():
        f = features(r, x.home, x.away)
        k = 5 * f["poss"] / 100
        lu = {tm: P.projected(tm, prob) for tm in (x.home, x.away)}
        full = {tm: P.projected(tm, {}) for tm in (x.home, x.away)}
        adj = {tm: P.adjustment(tm, lu[tm]) * k for tm in lu}
        adj0 = {tm: P.adjustment(tm, full[tm]) * k for tm in lu}
        f.update(homefield=1 - x.neutral, h_b2b=int(x.h_rest == 0), a_b2b=int(x.a_rest == 0),
                 d_avail=adj[x.home] - adj[x.away], s_avail=adj[x.home] + adj[x.away])
        margin = sum(v * f[c] for c, v in coefs["margin"].items())
        total = coefs["total"]["intercept"] + sum(
            v * f[c] for c, v in coefs["total"].items() if c != "intercept")
        w = coefs["margin"]["d_avail"]

        def missing(tm):
            m = sorted((x_ for x_, p in lu[tm].items() if p < 1),
                       key=lambda x_: -P.minutes.get(x_, 0))
            return ", ".join(f"{P.names.get(x_, x_)} {lu[tm][x_]:g}" for x_ in m
                             if P.minutes.get(x_, 0) >= 10)

        ln = lines.get(x.game_id, (np.nan, np.nan))
        rows.append(dict(
            date=x.game_date.date(), game_id=x.game_id,
            game=f"{x.away_abbr} @ {x.home_abbr}",
            model_spread=round(-margin, 1), line=round(-ln[0], 1) if pd.notna(ln[0]) else np.nan,
            model_total=round(total, 1), line_total=ln[1],
            inj_home=round(w * (adj[x.home] - adj0[x.home]), 1),
            inj_away=round(w * (adj[x.away] - adj0[x.away]), 1),
            home_missing=missing(x.home), away_missing=missing(x.away)))
    out = pd.DataFrame(rows)
    out["edge"] = (out.line - out.model_spread).round(1)
    out.to_csv(UPCOMING, index=False)
    print(f"injury report fetched {report_.fetched.iloc[0]} UTC; spreads home-perspective "
          f"(negative = home favored); inj_ = points the report costs each side; "
          f"edge = line - model (positive = model likes the home side)")
    for d, day in out.groupby("date"):
        print(f"\n{d}")
        print(day[["game", "model_spread", "line", "edge", "model_total", "line_total",
                   "inj_away", "inj_home"]].to_string(index=False))
        for y in day.itertuples():
            for side, miss in [("away", y.away_missing), ("home", y.home_missing)]:
                if miss:
                    team = y.game.split(" @ ")[0 if side == "away" else 1]
                    print(f"    {team}: {miss}")
    print(f"\nwrote {UPCOMING}")


if __name__ == "__main__":
    if sys.argv[1:2] == ["tune"]:
        tune()
    elif sys.argv[1:2] == ["upcoming"]:
        upcoming(int(sys.argv[2]) if len(sys.argv) > 2 else 2,
                 sys.argv[3] if len(sys.argv) > 3 else None)
    else:
        main()
