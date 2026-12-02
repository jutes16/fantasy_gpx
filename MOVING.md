# Moving fantasy_gpx to a new Mac

GitHub has `main` only. Everything below lives only on this Mac.

## What GitHub doesn't have

| what | where | if lost |
|---|---|---|
| Unpushed commit `818b594` "Week 11 graded; CLV uses the current kickoff; week 12 data" | branches `elway-totals`, `week11-graded` | gone |
| 26 uncommitted changes (NFL bets, Kalshi, pool data) plus new Kalshi snapshots | working tree on `elway-totals` | gone |
| A stash (`weekly_lines.xlsx` and 2 other files) | `git stash list` | gone |
| Your bet records: `my_bets.json`, `my_kalshi.json`, `prop_log.csv`, `pool_standings.json`, `dashboard_hq/`, `injuries/`, `odds/`, `elway/` | `nfl_bets/data/` (git-ignored) | gone |
| NBA injury-report snapshots | `nba_model/data/raw/injuries/` | gone |
| Downloads: NFL play-by-play (760 MB), NFL raw (320 MB), NBA box scores and odds (820 MB), fantasy data | `*/data/raw`, `nfl_model/data/pbp`, `nfl_fantasy/data/*` | re-fetchable, but NBA odds take ~20 min |
| The cloud data repo | `~/Documents/GitHub/fantasy_gpx-data` | re-clone from GitHub |
| **Secrets**: Kalshi private key | `~/.kalshi/kalshi_key.pem` | regenerate at Kalshi |
| **Secrets**: `KALSHI_API_KEY_ID`, `KALSHI_PRIVATE_KEY_PATH`, `ODDS_API_KEY`, `APIFY_TOKEN`, `MY_UNIT_DOLLARS` | `~/.zshrc` | regenerate at each service |
| Kalshi MCP server (`kalshi_hq`) | `~/.claude.json`, absolute paths to this Mac's conda python and repo | re-add |
| Claude scheduled tasks: Wed 10:06 ELWAY sheets, Sun 10:36 pool card (on); TNF close, Sun lineups (off) | `~/.claude/scheduled-tasks/` | rewrite |
| Claude memory for this project | `~/.claude/projects/-Users-jgilbert-Documents-GitHub-fantasy-gpx/` | small loss |
| Python env | conda env `neuron_mpi_arm64` (Python 3.11) | `requirements.txt` rebuilds it |

## Easiest: Migration Assistant

It copies your home folder, so the repo, data, keys, `~/.zshrc`, `~/.claude`
and Anaconda all come across at the same paths. Before running it:

1. Push the unpushed work (or let it ride along in the copied folder).
2. Remove the leftover worktree: `git worktree remove ../fantasy_gpx-bpm`.

After it: check the steps under "Verify", then turn the scheduled tasks
**off on the old Mac** so they don't run twice.

## By hand

### On the old Mac

1. Save the in-progress work to GitHub (it's another session's NFL work, so
   check it's at a stopping point first):
   ```
   cd ~/Documents/GitHub/fantasy_gpx
   git add -A && git commit -m "WIP before moving"
   git push -u origin elway-totals
   ```
2. Remove the leftover worktree: `git worktree remove ../fantasy_gpx-bpm`
3. Pack the repo and data, without the 1.2 GB `.venv` and caches (about 2 GB;
   `.git` comes along, so branches and the stash survive):
   ```
   cd ~/Documents/GitHub
   tar --exclude='.venv' --exclude='__pycache__' --exclude='.pytest_cache' \
       --exclude='.DS_Store' -czf ~/Desktop/fantasy_gpx_move.tgz fantasy_gpx fantasy_gpx-data
   ```
4. Pack the Claude files:
   ```
   cd ~ && tar -czf ~/Desktop/claude_move.tgz .claude/scheduled-tasks \
       .claude/projects/-Users-jgilbert-Documents-GitHub-fantasy-gpx/memory
   ```
5. Secrets go separately and never through GitHub or email: AirDrop or an
   encrypted drive for `~/.kalshi/kalshi_key.pem`, and the five `export`
   lines from `~/.zshrc` into your password manager.
6. Turn off the scheduled tasks here once the new Mac runs them.

### On the new Mac

1. Tools: `xcode-select --install` (git), [GitHub CLI](https://cli.github.com)
   then `gh auth login`, Miniconda, and the Claude desktop app.
2. Python:
   ```
   conda create -n fantasy python=3.11 -y && conda activate fantasy
   pip install -r ~/Documents/GitHub/fantasy_gpx/requirements.txt
   ```
3. Unpack to the **same path** (`~/Documents/GitHub/`). Claude keys its
   memory by folder path, and `sync_data.py` expects `fantasy_gpx-data` next
   to the repo:
   ```
   mkdir -p ~/Documents/GitHub && cd ~/Documents/GitHub && tar -xzf ~/Desktop/fantasy_gpx_move.tgz
   cd ~ && tar -xzf ~/Desktop/claude_move.tgz
   ```
   If your username isn't `jgilbert`, rename the memory folder to match the
   new path (`/` becomes `-`).
4. Secrets: put the key at `~/.kalshi/kalshi_key.pem` (`chmod 600`), and add
   the five `export` lines to `~/.zshrc` (fix `KALSHI_PRIVATE_KEY_PATH` if
   your home folder changed).
5. Kalshi MCP server, pointing at the new python:
   ```
   claude mcp add kalshi_hq --scope user -- "$(conda run -n fantasy which python3)" \
       ~/Documents/GitHub/fantasy_gpx/nfl_bets/kalshi_mcp.py
   ```

## Verify

```
cd ~/Documents/GitHub/fantasy_gpx
git status && git stash list && git log --oneline -3
python3 -m pytest nfl_bets/tests -q
cd nba_model && python3 nba_lite.py upcoming 1
```

In Claude: ask it to refresh your Kalshi positions (tests the MCP server and
key) and check the scheduled tasks list shows the Wednesday and Sunday tasks.
