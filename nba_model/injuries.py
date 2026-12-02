"""
ESPN's NBA injury report -> who is expected to play in upcoming games.

ESPN's feed lists every injured or suspended player with a status (Out,
Day-To-Day, Suspension) and a note on the next game ("questionable for
Wednesday's game..."). Each player gets a chance of playing:

    Out, Suspension                        0
    Day-To-Day, note says doubtful         0.25
    Day-To-Day, note says questionable     0.5   (also the default)
    Day-To-Day, note says probable         0.9
    Day-To-Day, note says available/will play   1

The note describes the team's NEXT game, so for games further out the
report is a guess. Player and team IDs are ESPN's, the same as the box scores.

Every fetch also saves a timestamped copy under data/raw/injuries/, so
over time there's a record of what was known before tip-off (needed to test
whether betting on injury news beats the line).

    python3 injuries.py               fetch the current report and print it
"""

import json
import os
import re
import sys
import urllib.request
from datetime import datetime, timezone

import pandas as pd

URL = "https://site.api.espn.com/apis/site/v2/sports/basketball/nba/injuries"
SNAPSHOTS = "data/raw/injuries"
OUT = "data/injuries.csv"

STATUS_PROB = {"Out": 0.0, "Suspension": 0.0}
NOTE_PROB = [                     # first match in the note wins
    (r"\bout\b|ruled out|will not play|won't play", 0.0),
    (r"doubtful", 0.25),
    (r"questionable|game-time", 0.5),
    (r"probable", 0.9),
    (r"available|will play|cleared to play|expected to play|will return", 1.0),
]
DEFAULT_PROB = 0.5


def play_prob(status, note):
    if status in STATUS_PROB:
        return STATUS_PROB[status]
    note = (note or "").lower()
    for pat, p in NOTE_PROB:
        if re.search(pat, note):
            return p
    return DEFAULT_PROB


def _athlete_id(a):
    for link in a.get("links", []):
        m = re.search(r"/id/(\d+)", link.get("href", ""))
        if m:
            return int(m.group(1))
    return None


def parse(d):
    rows = []
    for team in d.get("injuries", []):
        for i in team.get("injuries", []):
            a = i.get("athlete", {})
            status = i.get("status", "")
            note = i.get("shortComment", "")
            rows.append(dict(
                team=int(team["id"]), team_name=team.get("displayName"),
                player=_athlete_id(a), name=a.get("displayName"),
                status=status, play_prob=play_prob(status, note),
                updated=i.get("date"),
                return_date=(i.get("details") or {}).get("returnDate"),
                note=note))
    return pd.DataFrame(rows).dropna(subset=["player"]).astype({"player": int})


def fetch():
    req = urllib.request.Request(URL, headers={"User-Agent": "fantasy_gpx"})
    body = urllib.request.urlopen(req, timeout=30).read()
    os.makedirs(SNAPSHOTS, exist_ok=True)
    stamp = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H%M%SZ")
    with open(os.path.join(SNAPSHOTS, f"{stamp}.json"), "wb") as f:
        f.write(body)
    r = parse(json.loads(body))
    r["fetched"] = stamp
    r.to_csv(OUT, index=False)
    return r


def load(refresh=True):
    """The current report: fetched fresh unless refresh=False and a copy exists."""
    if refresh or not os.path.exists(OUT):
        try:
            return fetch()
        except Exception as e:
            if not os.path.exists(OUT):
                raise
            print(f"injury report fetch failed ({e}); using the saved one")
    return pd.read_csv(OUT)


if __name__ == "__main__":
    if sys.argv[1:]:
        raise SystemExit(__doc__)
    r = fetch()
    print(r.groupby("status").size().to_string())
    print(r[r.status != "Out"][["team_name", "name", "status", "play_prob", "note"]]
          .to_string(index=False, max_colwidth=70))
    print(f"wrote {OUT}: {len(r)} players")
