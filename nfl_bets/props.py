"""
Player props: who goes over or under, priced against the market, logged
before kickoff and graded afterwards. A paper test, like bets.py: nothing is bet.

    python3 props.py sheet 5              # props + Sleeper projections -> sheet, logged
    python3 props.py sheet 5 --cached     # re-use saved props (no credits)
    python3 props.py sheet 5 --no-log     # just print
    python3 props.py sheet 5 --no-kalshi  # leave Kalshi out
    python3 props.py grade 4              # results from Sleeper's box scores
    python3 props.py report

Kalshi's player-prop ladders ("<player>: N+ <stat>", public, no key) are added as one
more book at line N - 0.5, wherever a sportsbook quotes that line: over / yes at the ask, under / no at 1 - bid, each plus
Kalshi's fee, as American odds. Only two-sided quotes (bid-ask within 10c) count.
Kalshi competes for the best price but isn't part of the fair price (the sportsbooks'
median), and each pull is saved to data/kalshi/props_<season>_wk<NN>_<time>.csv.

Props come from The Odds API through ../nfl_fantasy/fantasy_props.py (same
saved files, so a week fetched there costs nothing here). For every player x
market, each book's line and de-vigged price is turned into an implied mean
(fantasy_props.implied_mean), and the market's fair mean is the median across
books. Two signals, each evaluated at the best offer across books:

  SHOP  the best offer is worth >= SHOP_EV against the OTHER books' fair price
        (an outlier line or a stale price; the classic line-shopping edge)
  PROJ  Sleeper's projection gives the side >= PROJ_EDGE more probability than
        the market's fair price (does Sleeper know something the market doesn't?)

Probabilities use the same shapes as the implied means (../nfl_fantasy/shapes.py,
measured from game logs by prop_shapes.py), so a Sleeper mean equal to the
market's gives exactly the market's probability:
  yards: the measured game / expected distribution for the line's volume band
  receptions, passing TDs: counts with the measured dispersion;
  anytime TD: P = 1 - exp(-expected TDs)

Every side in scope is logged (data/prop_log.csv), not just the flagged ones,
so the report can show how the signals do against the rest. In scope: prices
from -250 to +250, yardage lines of 15+ (150+ passing), and no SHOP on anytime
TD (no book quotes "No", so its fair price rests on an assumed vig). Rules match the
books': a player who doesn't play is void; a whole-number line can push.
"""

import os
import sys
from datetime import datetime, timezone

import numpy as np
import pandas as pd
import requests

from common import DATA, SEASON, american_to_decimal, kalshi_fee, schedule

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "nfl_fantasy"))
import fantasy_props as fp                  # noqa: E402
import shapes                               # noqa: E402
import history                              # noqa: E402
from weekly_stats import _normalize_name    # noqa: E402

LOG = os.path.join(DATA, "prop_log.csv")
SHOP_EV = 0.03          # best offer beats the other books' fair price by 3%+
PROJ_EDGE = 0.08        # Sleeper's P(side) is 8+ points above the market's fair P
# PICK: the props you'd actually bet. From the PROJ flags, keep those where the
# player's last 8 games beat this line on this side at least half the time and
# the matchup favours the side (opponent allows at least the league average to
# an over, at most to an under); no anytime TDs; then the PICK_MAX with the
# biggest Sleeper edge in the week. Backtest on weeks 4-5 (the rules were chosen
# on those same weeks, so treat it as a lead): all PROJ 52.4% vs the market's
# 50.4%, +1.7%, 124 a week; these 15 a week 66.7% vs 52.2%, +23.9% (+4.0% and
# +25.0% by week). Line shop (SHOP) is logged but not a pick: its profit was one
# week of long shots (-23.9% in week 4, +10.6% in week 5).
PICK_MAX = 15
MIN_BOOKS = 3           # books quoting the player x market (SHOP needs 2+ others)
# Scope: only lines and prices the probability shapes are good for. The yardage
# shapes were measured on starters' volume, so tiny lines (a QB's 0.5 rushing
# yards, a backup's 6.5 receiving) are out; long shots are out because nobody
# can de-vig them; anytime TD is "Yes" only at every book, so its fair price
# rests on an assumed vig: PROJ only, never SHOP.
MIN_LINE = {"player_pass_yds": 150, "player_rush_yds": 15, "player_reception_yds": 15}
MAX_PRICE, MIN_PRICE = 250, -250
POISSON = {"player_receptions", "player_pass_tds"}
SLEEPER_STAT = {"player_pass_yds": "pass_yd", "player_pass_tds": "pass_td",
                "player_rush_yds": "rush_yd", "player_reception_yds": "rec_yd",
                "player_receptions": "rec", "player_anytime_td": "td"}
SHORT = {"player_pass_yds": "pass yds", "player_pass_tds": "pass TDs",
         "player_rush_yds": "rush yds", "player_reception_yds": "rec yds",
         "player_receptions": "receptions", "player_anytime_td": "anytime TD"}


# ------------------------------------------------------------------ probabilities
def p_side(market, mean, line, side, qb=False):
    """(P(win), P(push)) for a side ("over"/"under"; "yes"/"no" for anytime TD)."""
    if market == "player_anytime_td" or market in shapes.YARD_MARKETS:
        over = shapes.p_over(market, mean, line, qb)       # no pushes: x.5 lines, or yes/no
        return (over if side in ("over", "yes") else 1 - over), 0.0
    phi = shapes.load()["counts"][market]
    k = np.floor(line)
    below = shapes.count_cdf(k - 1, mean, phi)            # P(X < k)
    at_or_below = shapes.count_cdf(k, mean, phi)
    if line == k:                                         # whole number: can push
        over, under, push = 1 - at_or_below, below, at_or_below - below
    else:
        over, under, push = 1 - at_or_below, at_or_below, 0.0
    return (over if side == "over" else under), push


def ev(p_win, p_push, price):
    """Expected profit per 1 unit staked at American odds."""
    return p_win * (american_to_decimal(price) - 1) - (1 - p_win - p_push)


# ------------------------------------------------------------------ offers
def offers(events):
    """One row per book x player x market x line: both prices and the de-vigged P."""
    rows = []
    for e in events:
        home, away = fp.odds_api._code(e["home_team"]), fp.odds_api._code(e["away_team"])
        for bk in e.get("bookmakers", []):
            for mk in bk.get("markets", []):
                if mk["key"] not in SLEEPER_STAT:
                    continue
                by = {}
                for o in mk["outcomes"]:
                    by.setdefault((o.get("description"), o.get("point")), {})[o["name"].lower()] = o["price"]
                for (player, line), px in by.items():
                    if mk["key"] == "player_anytime_td":
                        if "yes" not in px:
                            continue
                        py = 1 / american_to_decimal(px["yes"])
                        p = py / (py + 1 / american_to_decimal(px["no"])) if "no" in px \
                            else py / (1 + fp.YES_ONLY_VIG)
                    else:
                        if "over" not in px or "under" not in px or line is None:
                            continue
                        po, pu = (1 / american_to_decimal(px[s]) for s in ("over", "under"))
                        p = po / (po + pu)
                    rows.append(dict(player=player, away=away, home=home, kickoff=e["commence_time"],
                                     fetched_at=e.get("_fetched_at", ""), market=mk["key"],
                                     book=bk["title"], line=line if line is not None else 0.5,
                                     p=p, prices=px))
    return pd.DataFrame(rows)


# ------------------------------------------------------------------ Kalshi as a book
KALSHI_SERIES = {"KXNFLREC": "player_receptions", "KXNFLRECYDS": "player_reception_yds",
                 "KXNFLRSHYDS": "player_rush_yds", "KXNFLPASSYDS": "player_pass_yds",
                 "KXNFLPASSTDS": "player_pass_tds", "KXNFLTD": "player_anytime_td"}
KALSHI_MAX_SPREAD = 0.10     # only two-sided quotes: bid and ask within 10c
KALSHI_DIR = os.path.join(DATA, "kalshi")


def kalshi_path(week, season=SEASON):
    return os.path.join(KALSHI_DIR, f"props_{season}_wk{week:02d}_" + datetime.now(timezone.utc).strftime("%Y-%m-%dT%H%M%SZ") + ".csv")


def kalshi_quotes(week, season=SEASON, live=True):
    """Kalshi's "<player>: N+ <stat>" ladders as over/under quotes at line N - 0.5 (public, no key).
    live: fetch now and save a copy; otherwise the latest saved copy for the week (rebuilding a past week)."""
    import glob
    import re
    if not live:
        saved = sorted(glob.glob(os.path.join(KALSHI_DIR, f"props_{season}_wk{week:02d}_*.csv")))
        return pd.read_csv(saved[-1]) if saved else pd.DataFrame()
    import kalshi
    rows, now = [], datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    for series, market in KALSHI_SERIES.items():
        try:
            ms = kalshi.markets(series)
        except RuntimeError as e:
            print(f"Kalshi {series}: {e}")
            continue
        for m in ms:
            x = re.match(r"(.+?): (\d+)\+", m.get("title") or "")
            if x:
                rows.append(dict(fetched_at=now, ticker=m["ticker"], market=market, player=x[1], key=_normalize_name(x[1]),
                                 line=int(x[2]) - 0.5, bid=kalshi._f(m.get("yes_bid_dollars")),
                                 ask=kalshi._f(m.get("yes_ask_dollars")), volume=kalshi._f(m.get("volume_fp"))))
    q = pd.DataFrame(rows)
    if len(q):
        os.makedirs(KALSHI_DIR, exist_ok=True)
        q.to_csv(kalshi_path(week, season), index=False)
    return q


def _american(cost):
    """All-in cost of a $1 payout -> American odds."""
    d = 1 / cost
    return int(round((d - 1) * 100)) if d >= 2 else int(round(-100 / (d - 1)))


def kalshi_offers(q, off):
    """Kalshi quotes as extra offers for the players and markets the books cover: YES at the ask
    (over / anytime yes), NO at 1 - bid (under / no), each plus Kalshi's fee."""
    if q is None or q.empty or off.empty:
        return pd.DataFrame()
    q = q[(q.bid > 0) & (q.ask < 1) & (q.ask - q.bid <= KALSHI_MAX_SPREAD)]
    if q.market.eq("player_anytime_td").any():                       # anytime TD = "1+ touchdowns" only
        q = q[(q.market != "player_anytime_td") | (q.line == 0.5)]
    # only at lines the sportsbooks quote: Kalshi competes on price, not by adding alternate lines
    keys = off.assign(key=off.player.map(_normalize_name)).drop_duplicates(["key", "market", "line"])
    rows = []
    for x in q.merge(keys[["key", "market", "line", "player", "away", "home", "kickoff"]], on=["key", "market", "line"],
                     suffixes=("_k", "")).itertuples():
        yes, no = x.ask + kalshi_fee(x.ask), (1 - x.bid) + kalshi_fee(1 - x.bid)
        names = ("yes", "no") if x.market == "player_anytime_td" else ("over", "under")
        rows.append(dict(player=x.player, away=x.away, home=x.home, kickoff=x.kickoff, fetched_at=x.fetched_at,
                         market=x.market, book="Kalshi", line=x.line, p=(x.bid + x.ask) / 2,
                         prices={names[0]: _american(yes), names[1]: _american(no)}))
    return pd.DataFrame(rows)


SLP_COLS = ["key", "name", "pos", "team", "injury", "pass_yd", "pass_td", "rush_yd", "rec", "rec_yd", "td"]


def snapshot_path(week, season=SEASON):
    """Sleeper's projections as they were when this week's sheet was logged."""
    return os.path.join(fp.PROPS_DIR, f"{season}_wk{week:02d}_sleeper_at_log.csv")


def sleeper_means(week, season=SEASON):
    """Sleeper's current projected stats per player (key = normalized name)."""
    sl = fp.sleeper_projections(week, season)
    sl["td"] = sl.rush_td + sl.rec_td
    return sl[SLP_COLS].drop_duplicates("key")


def save_snapshot(slp, keys, week, season=SEASON):
    """Keep what Sleeper projects now for these players; earlier rows for others
    (players whose games have started) are left as they were."""
    path = snapshot_path(week, season)
    new = slp[slp.key.isin(keys)]
    if os.path.exists(path):
        old = pd.read_csv(path)
        new = pd.concat([old[~old.key.isin(new.key)], new], ignore_index=True)
    new.to_csv(path, index=False)


# ------------------------------------------------------------------ sheet
def build_sheet(off, slp):
    """Best offer per player x market x side, with fair and Sleeper probabilities."""
    off = off.copy()
    off["key"] = off.player.map(_normalize_name)
    slp = slp.set_index("key")
    qbs = set(slp.index[slp.pos == "QB"])
    off["qb"] = off.key.isin(qbs)
    off["mean"] = [fp.implied_mean(m, l, p, qb=q) for m, l, p, q in
                   zip(off.market, off.line, off.p, off.qb)]
    rows = []
    for (player, market), g in off.groupby(["player", "market"]):
        sb = g[g.book != "Kalshi"]                         # the sportsbooks set the fair price; Kalshi only competes on price
        books = sb.book.nunique()
        if books < MIN_BOOKS:
            continue
        r0 = sb.iloc[0]
        fair = float(sb["mean"].median())
        s = slp.loc[r0.key] if r0.key in slp.index else None
        smean = None if s is None else s[SLEEPER_STAT[market]]
        if smean is not None and (pd.isna(smean) or smean <= 0):
            smean = None                                   # Sleeper doesn't project this stat
        smean = None if smean is None else float(smean)
        best = {}
        for o in g.itertuples():
            others = sb[sb.book != o.book]["mean"]
            loo = float(others.median())                   # fair without this book
            for side, price in o.prices.items():
                pw, pp = p_side(market, loo, o.line, side, o.qb)
                e = ev(pw, pp, price)
                if side not in best or e > best[side]["ev_shop"]:
                    best[side] = dict(line=o.line, book=o.book, price=price, ev_shop=e)
        for side, b in best.items():
            if not (MIN_PRICE <= b["price"] <= MAX_PRICE) or b["line"] < MIN_LINE.get(market, 0):
                continue
            pf, ppf = p_side(market, fair, b["line"], side, r0.qb)
            row = dict(player=player, key=r0.key, game=f"{r0.away} @ {r0.home}", kickoff=r0.kickoff,
                       fetched_at=r0.fetched_at, market=market, side=side, books=books,
                       fair_mean=round(fair, 2), p_fair=round(pf, 4), **b,
                       pos=None if s is None else s.pos, team=None if s is None else s.team,
                       injury="" if s is None else s.injury,
                       slp_mean=None, p_slp=None, edge=None, ev_slp=None)
            if smean is not None:
                ps, pps = p_side(market, smean, b["line"], side, r0.qb)
                row.update(slp_mean=round(smean, 2), p_slp=round(ps, 4), edge=round(ps - pf, 4),
                           ev_slp=round(ev(ps, pps, b["price"]), 4))
            rows.append(row)
    d = pd.DataFrame(rows)
    if d.empty:
        return d
    d["ev_shop"] = d.ev_shop.round(4)
    d["shop"] = (d.ev_shop >= SHOP_EV) & (d.market != "player_anytime_td")
    d["proj"] = d.edge.fillna(0) >= PROJ_EDGE
    return d


def _fmt_price(a):
    return f"{int(a):+d}"


def print_sheet(d, week, top=15):
    def line(r):
        side = r.side.upper() if r.market != "player_anytime_td" else ("YES" if r.side == "yes" else "NO")
        ln = "" if r.market == "player_anytime_td" else f" {r.line:g}"
        slp = "      -" if pd.isna(r.p_slp) else f"{r.slp_mean:>7.1f}"
        ps = "    -" if pd.isna(r.p_slp) else f"{r.p_slp:>5.0%}"
        inj = {"Out": "OUT", "Questionable": "Q", "Doubtful": "D", "IR": "IR"}.get(r.injury, str(r.injury)[:3])
        return (f"  {r.player:<22}{str(r.team or ''):<5}{inj:<4}{SHORT[r.market]:<11}{side + ln:<11}"
                f"{_fmt_price(r.price):>6}{1 / american_to_decimal(r.price):>4.0%} {r.book:<13}{r.fair_mean:>7.1f}{r.p_fair:>6.0%}"
                f"{slp}{ps}{r.ev_shop:>+7.1%}{(r.ev_slp if pd.notna(r.ev_slp) else np.nan):>+7.1%}"
                f"{'' if pd.isna(r.hit_rate) else f'{r.hit_rate:.0%}':>7}"
                f"{'' if pd.isna(r.opp_factor) else f'{r.opp} {r.opp_factor:.2f}':>9}")
    hdr = (f"  {'player':<22}{'team':<5}{'inj':<4}{'market':<11}{'bet':<11}{'price':>6}{'imp':>4} {'book':<13}"
           f"{'mktavg':>7}{'P mkt':>6}{'Sleepr':>7}{'P slp':>5}{'EV mkt':>7}{'EV slp':>7}{'L8 hit':>7}{'opp':>9}")
    print("=" * 128)
    print(f"PLAYER PROPS  week {week}   {d.player.nunique()} players, {len(d)} priced sides, "
          f"best offer across books")
    print("=" * 128)
    if "pick" in d and d.pick.any():
        print(f"\nPICKS: the {PICK_MAX} to bet (PROJ, recent form and matchup agree, no anytime TD; biggest edges)")
        print(hdr)
        for r in d[d.pick].sort_values("edge", ascending=False).itertuples():
            print(line(r))
    print(f"\nPROJ: Sleeper's P(side) {PROJ_EDGE:.0%}+ above the market's fair P  (overs and unders)")
    print(hdr)
    for r in d[d.proj].sort_values("edge", ascending=False).head(top).itertuples():
        print(line(r))
    print(f"\nSHOP: best offer worth {SHOP_EV:.0%}+ against the other books' fair price")
    print(hdr)
    for r in d[d.shop].sort_values("ev_shop", ascending=False).head(top).itertuples():
        print(line(r))
    print(f"\n  {int(d.proj.sum())} PROJ and {int(d.shop.sum())} SHOP flags "
          f"({int((d.proj & d.shop).sum())} both).  mktavg / Sleepr: projected stat; "
          "EV per 1 unit at the price shown; imp = the price's implied probability (Kalshi: after its fee).")
    print("  L8 hit: share of his last 8 games that would have won this bet at this line. opp: the")
    print("  opponent's allowed / league average for his position and stat (>1 = soft for overs).")
    if d.injury.isin(["Out", "Doubtful", "IR"]).any():
        print("  Check injuries: a player who doesn't play is void, but the line may already be stale.")


# ------------------------------------------------------------------ log
COLS = ["week", "logged_at", "player", "key", "pos", "team", "game", "kickoff", "market", "side",
        "line", "book", "price", "books", "fair_mean", "p_fair", "slp_mean", "p_slp", "edge",
        "ev_shop", "ev_slp", "shop", "proj", "pick", "injury", "hist_n", "hist_avg", "l8_avg", "hit_rate",
        "hit_l5", "hit_l10", "hit_season", "opp", "opp_factor", "opp_rank", "actual", "result", "units"]


PICK_RULE_FROM = 7      # first week the PICK rule hadn't seen (it was chosen on weeks 4-5)


def mark_picks(d, form=True):
    """The week's PICK flags (see PICK_MAX), ranked across every game of the week.
    form=False drops the recent-form condition (for the report's comparison)."""
    over = d.side.isin(["over", "yes"])
    fav = pd.Series(np.where(over, d.opp_factor, 1 / d.opp_factor), index=d.index)
    proj = d.proj.astype(str).str.lower() == "true"
    ok = proj & (fav >= 1) & (d.market != "player_anytime_td")
    if form:
        ok &= d.hit_rate >= 0.5
    pick = pd.Series(False, index=d.index)
    for _, idx in d[ok].groupby("week").groups.items():
        pick[d.loc[idx].sort_values("edge", ascending=False).head(PICK_MAX).index] = True
    return pick


def write_log(d, week):
    """Replace this week's rows for these games (latest pre-kickoff view wins)."""
    d = d.copy()
    d["week"] = week
    d["logged_at"] = d.fetched_at.where(d.fetched_at.astype(bool),
                                        datetime.now(timezone.utc).isoformat(timespec="seconds"))
    for c in ("actual", "result", "units"):
        d[c] = None
    old = pd.read_csv(LOG) if os.path.exists(LOG) else pd.DataFrame(columns=COLS)
    old = old.reindex(columns=COLS)
    keep = ~((old.week == week) & old.game.isin(d.game))
    d["pick"] = False
    out = pd.concat([old[keep], d[COLS]], ignore_index=True)
    out["pick"] = mark_picks(out)
    os.makedirs(DATA, exist_ok=True)
    out.to_csv(LOG, index=False)
    print(f"\nlogged {len(d)} sides for week {week} -> {os.path.relpath(LOG)}")


def sheet(week, cached=False, log=True, season=SEASON, kalshi=True):
    events = fp.fetch_props(week, season, cached=cached)
    now = pd.Timestamp.now(tz="UTC")
    if not cached:
        events = [e for e in events if pd.Timestamp(e["commence_time"]) > now]
    off = offers(events)
    if off.empty:
        raise SystemExit("no props -- check ODDS_API_KEY, or fetch with fantasy_props.py first")
    started = cached and pd.Timestamp(off.kickoff.min()) < now
    if kalshi:                                 # Kalshi's prop ladders as one more book (free)
        k = kalshi_offers(kalshi_quotes(week, season, live=not started), off)
        print(f"Kalshi: {len(k)} prop quotes matched to the books' players" + (" (saved copy)" if started else ""))
        off = pd.concat([off, k], ignore_index=True) if len(k) else off
    snap = snapshot_path(week, season)
    if started:
        # rebuilding a week that has started: use Sleeper as it was when logged, never today's
        if not os.path.exists(snap):
            raise SystemExit(f"no Sleeper snapshot from before kickoff ({os.path.relpath(snap)})")
        slp = pd.read_csv(snap)
        slp["injury"] = slp.injury.fillna("")
        print(f"Sleeper projections as logged before kickoff ({os.path.relpath(snap)})")
    else:
        slp = sleeper_means(week, season)
        if log:
            save_snapshot(slp, set(off.player.map(_normalize_name)), week, season)
    d = build_sheet(off, slp)
    d = history.features(d, season, week)      # player history and matchup, games before this week only
    d["week"] = week
    d["pick"] = mark_picks(d)                  # re-marked across the whole week when logged
    print_sheet(d, week)
    if log:
        write_log(d, week)
    return d


# ------------------------------------------------------------------ grade
def box_scores(week, season=SEASON):
    url = (f"https://api.sleeper.app/stats/nfl/{season}/{week}?season_type=regular"
           + "".join(f"&position%5B%5D={p}" for p in ("QB", "RB", "WR", "TE")))
    r = requests.get(url, timeout=60)
    r.raise_for_status()
    rows = []
    for x in r.json():
        p, s = x.get("player") or {}, x.get("stats") or {}
        name = f"{p.get('first_name', '')} {p.get('last_name', '')}".strip()
        played = (s.get("gp") or 0) > 0 or (s.get("off_snp") or 0) > 0
        rows.append(dict(key=_normalize_name(name), team=x.get("team"), played=played,
                         pass_yd=s.get("pass_yd") or 0, pass_td=s.get("pass_td") or 0,
                         rush_yd=s.get("rush_yd") or 0, rec=s.get("rec") or 0,
                         rec_yd=s.get("rec_yd") or 0,
                         td=(s.get("rush_td") or 0) + (s.get("rec_td") or 0)))
    return pd.DataFrame(rows)


def settle(market, side, line, actual):
    if market == "player_anytime_td":
        won = actual >= 1
        return "win" if won == (side == "yes") else "loss"
    if actual == line:
        return "push"
    return "win" if (actual > line) == (side == "over") else "loss"


def grade(week, season=SEASON):
    if not os.path.exists(LOG):
        raise SystemExit("no prop log yet")
    log = pd.read_csv(LOG)
    log["result"] = log.result.astype(object)
    wk = log.week == week
    if not wk.any():
        raise SystemExit(f"nothing logged for week {week}")
    sched = schedule(season, week)
    final = set(f"{a} @ {h}" for a, h, res in zip(sched.away, sched.home, sched.result) if pd.notna(res))
    box = box_scores(week, season)
    teams = box.set_index(["key", "team"])
    by_key = box.drop_duplicates("key", keep=False).set_index("key")   # unambiguous names
    for i in log.index[wk]:
        r = log.loc[i]
        if r.game not in final:                 # not played yet: ungraded, not void
            log.loc[i, ["actual", "result", "units"]] = [None, None, None]
            continue
        b = teams.loc[(r.key, r.team)] if (r.key, r.team) in teams.index else \
            (by_key.loc[r.key] if r.key in by_key.index else None)
        if isinstance(b, pd.DataFrame):
            b = b.iloc[0]
        if b is None or not b.played:
            log.loc[i, ["actual", "result", "units"]] = [None, "void", 0.0]
            continue
        a = float(b[SLEEPER_STAT[r.market]])
        res = settle(r.market, r.side, r.line, a)
        u = {"win": american_to_decimal(r.price) - 1, "loss": -1.0, "push": 0.0}[res]
        log.loc[i, ["actual", "result", "units"]] = [a, res, round(u, 4)]
    log.to_csv(LOG, index=False)
    g = log[wk]
    print(f"week {week}: graded {g.result.isin(['win', 'loss', 'push']).sum()} sides, {(g.result == 'void').sum()} void, "
          f"{g.result.isna().sum()} waiting on their game")
    report(log[wk], title=f"WEEK {week}")


# ------------------------------------------------------------------ report
def _row(label, g):
    g = g[g.result.isin(["win", "loss", "push"])]
    if g.empty:
        return f"  {label:<34}{'-':>5}"
    w, l, p = (g.result == s for s in ("win", "loss", "push"))
    n = len(g)
    exp = g.p_fair.mean()
    rate = w.sum() / max(w.sum() + l.sum(), 1)
    return (f"  {label:<34}{n:>5}  {w.sum():>4}-{l.sum()}-{p.sum():<4}{rate:>7.1%}{exp:>8.1%}"
            f"{g.units.sum():>+9.1f}{g.units.sum() / n:>+8.1%}")


FORM_BUCKETS = [("under 40%", 0, 0.4), ("40% to 60%", 0.4, 0.6), ("60% and up", 0.6, 1.01)]
MATCHUP_BUCKETS = [("tough (10%+ below average)", 0, 1 / 1.1), ("neutral", 1 / 1.1, 1.1),
                   ("soft (10%+ above average)", 1.1, 99)]


def report(log=None, title="ALL WEEKS"):
    if log is None:
        if not os.path.exists(LOG):
            raise SystemExit("no prop log yet")
        log = pd.read_csv(LOG)
    log = log[log.result.notna()]
    if log.empty:
        print("nothing graded yet")
        return
    for c in ("shop", "proj"):
        log[c] = log[c].astype(str).str.lower() == "true"
    print("=" * 84)
    print(f"PLAYER PROPS -- {title}   (1 unit per side at the logged best price)")
    print("=" * 84)
    print(f"  {'':<34}{'n':>5}  {'W-L-P':<9}{'win%':>7}{'mkt P':>8}{'units':>9}{'ROI':>8}")
    print(_row("every priced side", log))
    print(_row("  overs / yes", log[log.side.isin(["over", "yes"])]))
    print(_row("  unders / no", log[log.side.isin(["under", "no"])]))
    print(_row(f"SHOP (EV vs other books >= {SHOP_EV:.0%})", log[log.shop]))
    print(_row(f"PROJ (Sleeper edge >= {PROJ_EDGE:.0%})", log[log.proj]))
    print(_row("  PROJ overs / yes", log[log.proj & log.side.isin(["over", "yes"])]))
    print(_row("  PROJ unders / no", log[log.proj & log.side.isin(["under", "no"])]))
    print(_row("SHOP and PROJ", log[log.shop & log.proj]))
    if "pick" in log:
        pk = log.pick.astype(str).str.lower() == "true"
        print(_row(f"PICK (the {PICK_MAX} a week you'd bet)", log[pk]))
        if "hit_rate" in log and log.hit_rate.notna().any():
            nf = mark_picks(log, form=False)
            print(f"\n  Does the recent-form rule earn its place? The current PICK rule vs the same rule")
            print(f"  without it (Sleeper edge + matchup, no anytime TD, top {PICK_MAX} a week):")
            for lab, wk in ((f"weeks before {PICK_RULE_FROM} (rule chosen here)", log.week < PICK_RULE_FROM),
                            (f"week {PICK_RULE_FROM} on (unseen)", log.week >= PICK_RULE_FROM)):
                if not wk.any():
                    continue
                print(f"    {lab}:")
                print(_row("      with recent form (current)", log[pk & wk]))
                print(_row("      without recent form", log[nf & wk]))
                print(_row("        only in without (form dropped them)", log[nf & ~pk & wk]))
    # each prop once (over / yes side): the under's edge is the over's, negated
    print("\n  Sleeper edge on the over / yes (P slp - P mkt), each prop once:")
    e = log[log.edge.notna() & log.side.isin(["over", "yes"])]
    for lo, hi in [(-1, -0.08), (-0.08, -0.03), (-0.03, 0.03), (0.03, 0.08), (0.08, 1)]:
        print(_row(f"    {lo:+.0%} to {hi:+.0%}" if abs(lo) < 1 and abs(hi) < 1 else
                   (f"    below {hi:+.0%}" if lo == -1 else f"    {lo:+.0%} and up"),
                   e[(e.edge >= lo) & (e.edge < hi)]))
    if "hit_rate" in log:
        # one row per prop (the over / yes side): both sides are logged, and an over that hit
        # in 7 of 8 games is an under that hit in 1, so counting both would mirror every result
        ov = log[log.side.isin(["over", "yes"])]
        h = ov[ov.hit_rate.notna()]
        print("\n  Recent form (overs / yes, each prop once): share of his last 8 games over this line:")
        for lab, lo, hi in FORM_BUCKETS:
            print(_row(f"    {lab}", h[(h.hit_rate >= lo) & (h.hit_rate < hi)]))
        m = ov[ov.opp_factor.notna()]
        print("\n  Matchup (overs / yes): what the defense allows his position vs league average:")
        for lab, lo, hi in MATCHUP_BUCKETS:
            print(_row(f"    {lab}", m[(m.opp_factor >= lo) & (m.opp_factor < hi)]))
    print("\n  PROJ by market:")
    for m, g in log[log.proj].groupby("market"):
        print(_row(f"    {SHORT[m]}", g))
    print("\n  win% vs mkt P: how often the side won vs how often the market's fair price said it")
    print("  would. ROI includes the vig. Props carry ~5-10% vig, so a flat bettor starts behind.")


def main():
    a = sys.argv[1:]
    if not a or a[0] not in ("sheet", "grade", "report"):
        raise SystemExit(__doc__)
    if a[0] == "report":
        return report()
    week = int(a[1])
    if a[0] == "grade":
        return grade(week)
    sheet(week, cached="--cached" in a, log="--no-log" not in a, kalshi="--no-kalshi" not in a)


if __name__ == "__main__":
    main()
