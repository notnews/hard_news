"""Stratified sample of moments of airtime from the caption frame.

A moment is one second of a recorded newscast; the story on air at that second is what gets coded, so the share of
moments in soft stories estimates the soft share of airtime. Strata are network x year x weekday/weekend. Within a
stratum the recordings are laid end to end in air-date order and the moments are a systematic sample of that line
(random start, fixed spacing): every second in the stratum has the same chance of selection, and the draws spread
evenly over the calendar. The weight of a moment is the stratum's recorded minutes per sampled moment.

Writes data/raw/captions_sample.csv.gz.
"""

from __future__ import annotations

import gzip
import math
import random
from pathlib import Path

import polars as pl

ROOT = Path(__file__).resolve().parents[1]
FRAME = ROOT / "data" / "raw" / "captions_frame.csv.gz"
OUT = ROOT / "data" / "raw" / "captions_sample.csv.gz"
SEED = 20261030
# About a third of a recording is commercials, promos and the neighbouring programmes, so 320 moments per
# network-year leave roughly 200 in news stories (600 a year across the three networks).
PER_NETWORK_YEAR = 320


def draw(cell: pl.DataFrame, n: int, rng: random.Random) -> list[dict]:
    seconds = (cell["runtime_minutes"] * 60).floor().cast(pl.Int64).to_list()
    ends = [sum(seconds[: i + 1]) for i in range(len(seconds))]
    total = ends[-1]
    step = total / n
    start = rng.uniform(0, step)
    out, b = [], 0
    for k in range(n):
        t = start + k * step
        while ends[b] <= t:
            b += 1
        offset = int(t - (ends[b - 1] if b else 0))
        out.append({**cell.row(b, named=True), "offset_seconds": offset, "weight_minutes": total / 60 / n})
    return out


def main() -> None:
    frame = pl.read_csv(FRAME).with_columns(
        pl.col("aired").str.to_date().alias("day"),
    )
    frame = frame.with_columns(
        pl.col("day").dt.year().alias("year"),
        pl.when(pl.col("day").dt.weekday() >= 6).then(pl.lit("weekend")).otherwise(pl.lit("weekday")).alias("daytype"),
    ).sort(["network", "year", "daytype", "aired"])
    rng = random.Random(SEED)
    rows = []
    for (net, year), ny in frame.group_by(["network", "year"], maintain_order=True):
        minutes = ny.group_by("daytype", maintain_order=True).agg(pl.col("runtime_minutes").sum())
        share = dict(zip(minutes["daytype"], minutes["runtime_minutes"] / minutes["runtime_minutes"].sum()))
        # proportional allocation by recorded airtime, the weekday cell taking the rounding
        n_weekend = round(PER_NETWORK_YEAR * share.get("weekend", 0))
        alloc = {"weekend": n_weekend, "weekday": PER_NETWORK_YEAR - n_weekend}
        for (daytype,), cell in ny.group_by(["daytype"], maintain_order=True):
            for r in draw(cell, alloc[daytype], rng):
                rows.append({**r, "stratum": f"{net}_{year}_{daytype}", "stratum_n": alloc[daytype]})
    sample = (
        pl.DataFrame(rows)
        .with_columns(
            (pl.col("offset_seconds") // 60).alias("minute"),
            (pl.col("offset_seconds") % 60).alias("second"),
        )
        .sort(["stratum", "aired", "offset_seconds"])
        .with_row_index("moment_id", offset=1)
        .with_columns(pl.lit(SEED).alias("seed"))
        .select(
            "moment_id",
            "stratum",
            "network",
            "year",
            "daytype",
            "aired",
            "station",
            "identifier",
            "runtime_minutes",
            "offset_seconds",
            "minute",
            "second",
            "weight_minutes",
            "stratum_n",
            "seed",
        )
    )
    assert sample.height == PER_NETWORK_YEAR * frame.select(pl.struct("network", "year").n_unique()).item()
    assert math.isclose(sample["weight_minutes"].sum(), frame["runtime_minutes"].sum(), rel_tol=1e-9)
    with gzip.open(OUT, "wb") as fh:
        sample.write_csv(fh)
    print(f"{sample.height} moments in {sample['stratum'].n_unique()} strata")


if __name__ == "__main__":
    main()
