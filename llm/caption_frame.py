"""Sampling frame of network evening newscasts in the Internet Archive's TV News Archive.

Lists every item of ABC World News, CBS Evening News (CBS Weekend News on weekends from 2016) and NBC Nightly News
aired 2010-2021 (metadata only, no captions), then keeps one airing per network and day: several affiliates carry the
same national broadcast, so each day takes the station with the most airings of that newscast overall. Left out, and
listed with the reason in data/raw/captions_excluded.csv: airings that start outside the evening (overnight reruns,
whose local date is the next day), recordings longer than 40 minutes (special coverage) and recordings shorter than
25 minutes (incomplete). Writes the search snapshot and the frame to data/raw/.
"""

from __future__ import annotations

import csv
import gzip
import re
import sys
from collections import Counter
from datetime import UTC, date, datetime, timedelta
from pathlib import Path

import internetarchive

ROOT = Path(__file__).resolve().parents[1]
FIRST, LAST = "2010-01-01", "2021-12-31"
SHORTEST, LONGEST = 25, 40
EVENING = range(15, 21)  # local start hour, 3pm to 8:59pm
# The metadata date is UTC, so the search runs a day past LAST to catch the West Coast airings of its evening.
QUERY = (
    'collection:tvarchive AND title:("World News" OR "Evening News" OR "Weekend News" OR "Nightly News") '
    f"AND date:[{FIRST} TO {date.fromisoformat(LAST) + timedelta(days=1)}]"
)
FIELDS = ["identifier", "date", "contributor", "title", "runtime"]
# The national newscasts and nothing else: ABC's overnight "World News Now", NBC's "Kids Edition" special and local
# "Evening News" shows are out.
NEWSCASTS = {
    "ABC": re.compile(r"^ABC('s)? World News(?! Now)"),
    "CBS": re.compile(r"^CBS (Evening|Weekend) News(?! Plus)"),
    "NBC": re.compile(r"^NBC Nightly News(?!.*Kids Edition)"),
}


def network(title: str) -> str | None:
    for name, pattern in NEWSCASTS.items():
        if pattern.match(title):
            return name
    return None


def local_start(title: str) -> datetime | None:
    """Start in the station's own time zone, from the title ("... : KPIX : July 17, 2016 5:30pm-6:31pm PDT").

    The metadata date is UTC, which puts West Coast evening broadcasts on the next day."""
    m = re.search(r" : ([A-Z][a-z]+ \d{1,2}, \d{4}) (\d{1,2}:\d{2}[ap]m)-", title)
    return datetime.strptime(f"{m.group(1)} {m.group(2)}", "%B %d, %Y %I:%M%p") if m else None


def exclusion(hit: dict) -> str | None:
    if hit["start_hour"] not in EVENING:
        return "not an evening airing"
    if hit["runtime_minutes"] is None:
        return "no runtime"
    if hit["runtime_minutes"] > LONGEST:
        return "longer than 40 minutes"
    if hit["runtime_minutes"] < SHORTEST:
        return "shorter than 25 minutes"
    return None


def minutes(runtime: str) -> float | None:
    parts = [int(p) for p in re.findall(r"\d+", runtime or "")]
    if len(parts) == 3:
        return parts[0] * 60 + parts[1] + parts[2] / 60
    if len(parts) == 2:
        return parts[0] + parts[1] / 60
    return None


def main() -> None:
    fetched = datetime.now(UTC).isoformat()
    hits = []
    for hit in internetarchive.search_items(QUERY, fields=FIELDS):
        title = hit.get("title", "")
        net = network(title)
        if net is None:
            continue
        start = local_start(title)
        if start is None:
            raise ValueError(f"no air date in title: {title!r}")
        aired = start.date().isoformat()
        if not FIRST <= aired <= LAST:
            continue
        hits.append(
            {
                "identifier": hit["identifier"],
                "network": net,
                "station": hit.get("contributor", ""),
                "aired": aired,
                "start_hour": start.hour,
                "aired_utc": hit.get("date", ""),
                "title": title,
                "runtime_minutes": minutes(hit.get("runtime", "")),
                "fetched_at": fetched,
            }
        )
    hits.sort(key=lambda h: (h["network"], h["aired"], h["station"], h["identifier"]))
    raw = ROOT / "data" / "raw" / "captions_items.csv.gz"
    with gzip.open(raw, "wt", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=list(hits[0]))
        w.writeheader()
        w.writerows(hits)

    excluded = [{**h, "reason": exclusion(h)} for h in hits if exclusion(h)]
    complete = [h for h in hits if not exclusion(h)]
    with open(ROOT / "data" / "raw" / "captions_excluded.csv", "w", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=list(excluded[0]))
        w.writeheader()
        w.writerows(excluded)

    # One airing per network and day, from the station that carries the newscast most often.
    rank = Counter((h["network"], h["station"]) for h in complete)
    chosen: dict[tuple[str, str], dict] = {}
    for h in complete:
        key = (h["network"], h["aired"])
        best = chosen.get(key)
        if best is None or rank[(h["network"], h["station"])] > rank[(best["network"], best["station"])]:
            chosen[key] = h
    frame = sorted(chosen.values(), key=lambda h: (h["network"], h["aired"]))
    out = ROOT / "data" / "raw" / "captions_frame.csv.gz"
    with gzip.open(out, "wt", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=list(frame[0]))
        w.writeheader()
        w.writerows(frame)
    print(f"{len(hits)} items, {len(excluded)} excluded, {len(frame)} network-days", file=sys.stderr)


if __name__ == "__main__":
    main()
