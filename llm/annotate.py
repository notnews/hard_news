"""Code Vanderbilt abstracts with Muse Spark under the 2020 coding scheme.

Usage (from the repository root, inside the llm/ environment):
  uv run --project llm python llm/annotate.py pilot  --cap 1
  uv run --project llm python llm/annotate.py sample --cap 1
  uv run --project llm python llm/annotate.py years 1988 1997 --cap 4
  uv run --project llm python llm/annotate.py all --cap 30

Every request is cached by museclient under data/derived/muse, so a rerun pays nothing for finished batches. The
pilot stage asks for evidence excerpts and writes llm/pilot.csv; the sample stage does the same and writes
data/raw/llm_sample_codes.csv; the archive stages ask for labels only and append to data/raw/llm_labels.csv.gz.
llm/MANIFEST.json records prompt hashes, counts and spend.
"""

from __future__ import annotations

import argparse
import concurrent.futures as cf
import csv
import gzip
import hashlib
import json
import random
import sys
import time
from pathlib import Path

import polars as pl

sys.path.insert(0, str(Path(__file__).resolve().parent))
from museclient import BudgetError, Client, ResponseError, UnknownOutcomeError  # noqa: E402
from museclient.client import sdk_transport  # noqa: E402
from notnews import measurement as notnews_measurement  # noqa: E402

from measurement import DEFINITION_VERSION, OUTPUT_RULES, prompt_sha, prompt_text, response_schema  # noqa: E402

# Calls take about 40-60 seconds; the provider occasionally stalls every open request, and a stalled request
# should release its worker quickly (museclient sends it again as a fresh request on the next pass).
TIMEOUT_SECONDS = 100


def transport(body, key):
    return sdk_transport(body, key, timeout=TIMEOUT_SECONDS)


ROOT = Path(__file__).resolve().parents[1]
FRAME = ROOT / "data" / "derived" / "frame_texts.csv.gz"
SEGMENTS = ROOT / "data" / "raw" / "sample_segments.csv"
GOLD = ROOT / "data" / "raw" / "gold_items.csv"
WORKDIR = ROOT / "data" / "derived" / "muse"
LABELS = ROOT / "data" / "raw" / "llm_labels.csv.gz"
MANIFEST = ROOT / "llm" / "MANIFEST.json"
CHECKPOINT = ROOT / "data" / "derived" / "llm_checkpoint.csv.gz"
BATCH = 30
HELD_OUT_GOLD = 100
MODEL_FIELDS = ["news", "geography"]
EVIDENCE_FIELDS = ["news_evidence", "news_reason", "geography_evidence", "geography_reason"]


class PaperRubric:
    """The 2020 coding scheme: hard/soft news and geographic focus, versioned in measurement.py."""

    name = "paper"
    definition_version = DEFINITION_VERSION

    def __init__(self, evidence: bool):
        self.evidence = evidence
        self.fields = MODEL_FIELDS + (EVIDENCE_FIELDS if evidence else [])

    def prompt(self) -> str:
        return prompt_text(self.evidence)

    def schema(self) -> dict:
        return response_schema(self.evidence)

    def sha(self) -> str:
        return prompt_sha(self.evidence)

    def parse(self, item: dict, abstract: str) -> dict:
        row = {f: item.get(f) for f in self.fields}
        row["status"] = "classified" if item["news"] and item["geography"] else "insufficient_evidence"
        if self.evidence:
            for axis in ("news", "geography"):
                ex = alnum(item.get(f"{axis}_evidence") or "")
                if ex and ex not in alnum(abstract):
                    row["status"] = "evidence_not_in_text"
        return row


class NotnewsRubric:
    """notnews's two-axis public-affairs rubric, imported from the package so the text and the validator are its own."""

    name = "notnews"
    definition_version = notnews_measurement.DEFINITION_VERSION
    measures = list(notnews_measurement.MEASURES)
    fields = ["political_relevance", "societal_focus", "label"] + [
        f"{m}_{part}" for m in notnews_measurement.MEASURES for part in ("evidence", "justification")
    ]

    def prompt(self) -> str:
        return "\n".join([notnews_measurement.rubric_prompt(), OUTPUT_RULES])

    def schema(self) -> dict:
        axis = notnews_measurement.response_schema()["properties"][self.measures[0]]
        item = {
            "type": "object",
            "properties": {"id": {"type": "integer"}, **{m: axis for m in self.measures}},
            "required": ["id"] + self.measures,
            "additionalProperties": False,
        }
        return {
            "type": "object",
            "properties": {"results": {"type": "array", "items": item}},
            "required": ["results"],
            "additionalProperties": False,
        }

    def sha(self) -> str:
        body = json.dumps(
            {"rubric": notnews_measurement.rubric_hash(), "prompt": self.prompt(), "schema": self.schema()},
            sort_keys=True,
        )
        return hashlib.sha256(body.encode()).hexdigest()

    def parse(self, item: dict, abstract: str) -> dict:
        try:
            parsed = notnews_measurement.parse_annotation(json.dumps({m: item[m] for m in self.measures}), abstract)
        except (ValueError, TypeError, KeyError) as err:
            row = {f: None for f in self.fields}
            row["status"] = f"invalid_response:{str(err)[:60]}"
            return row
        row = {f: parsed.get(f) for f in self.fields}
        row["status"] = parsed["status"]
        return row


def text_sha(text: str) -> str:
    return hashlib.sha256(text.encode()).hexdigest()


def alnum(text: str) -> str:
    return "".join(ch for ch in text.lower() if ch.isalnum())


def load_frame() -> pl.DataFrame:
    return pl.read_csv(FRAME, schema_overrides={"sample_id": pl.Utf8, "special": pl.Utf8}).with_columns(
        pl.col("special") == "TRUE"
    )


def gold_split() -> tuple[set[str], set[str]]:
    """Gold items split once by a hash of their id: the held-out half never appears in a pilot."""
    gold = pl.read_csv(GOLD, schema_overrides={"sample_id": pl.Utf8})
    ids = sorted(gold["sample_id"].to_list(), key=lambda s: hashlib.sha256(s.encode()).hexdigest())
    return set(ids[:HELD_OUT_GOLD]), set(ids[HELD_OUT_GOLD:])


def pilot_items(frame: pl.DataFrame) -> pl.DataFrame:
    """200 sampled segments: 60 pilot-eligible gold items (20 with a soft key), 70 with one soft vote, 70 at random."""
    rng = random.Random(20201001)
    held_out, eligible = gold_split()
    seg = pl.read_csv(SEGMENTS, schema_overrides={"sample_id": pl.Utf8}, infer_schema_length=10000)
    gold = pl.read_csv(GOLD, schema_overrides={"sample_id": pl.Utf8})
    in_sample = set(frame.filter(pl.col("sample_id").is_not_null())["sample_id"])
    soft_gold = set(gold.filter(pl.col("hard_news_gold").str.contains("soft"))["sample_id"]) & eligible & in_sample
    hard_gold = (eligible & in_sample) - soft_gold
    votes = seg.with_columns(
        (sum((pl.col(f"news_coder_{i}") == "soft").cast(pl.Int32) for i in (1, 2, 3))).alias("k_soft")
    )
    one_vote = set(votes.filter(pl.col("k_soft") == 1)["sample_id"]) - held_out
    everyone = set(seg["sample_id"]) - held_out
    n_soft = min(20, len(soft_gold))
    chosen = set(rng.sample(sorted(soft_gold), n_soft)) | set(rng.sample(sorted(hard_gold), 60 - n_soft))
    chosen |= set(rng.sample(sorted(one_vote - chosen), 70))
    chosen |= set(rng.sample(sorted(everyone - chosen), 70))
    return frame.filter(pl.col("sample_id").is_in(list(chosen)))


def batches(items: pl.DataFrame, size: int = BATCH) -> list[pl.DataFrame]:
    """Distinct texts, in a fixed order so that reruns hit the cache, in groups of `size`."""
    distinct = (
        items.with_columns(pl.col("abstract").map_elements(text_sha, return_dtype=pl.Utf8).alias("text_sha"))
        .unique(subset=["text_sha"], keep="first")
        .sort(["year", "archive_row"])
    )
    return [distinct.slice(i, size) for i in range(0, distinct.height, size)]


def code_batch(client: Client, batch: pl.DataFrame, rubric) -> list[dict]:
    listing = "\n".join(f"{i}\t{t}" for i, t in enumerate(batch["abstract"].to_list(), start=1))
    messages = [
        {"role": "system", "content": rubric.prompt()},
        {"role": "user", "content": listing},
    ]
    schema = rubric.schema()
    base = {"model": client.model, "prompt_sha": rubric.sha(), "definition_version": rubric.definition_version}
    evidence = getattr(rubric, "evidence", True)
    max_tokens = 14000 if evidence else 6000
    rows = []
    try:
        try:
            answer, call = client.complete(
                messages, schema, name="vtna_codes", max_completion_tokens=max_tokens, with_call=True
            )
        except ResponseError:
            # a response that came back but failed the contract is retried once as a new request
            answer, call = client.complete(
                messages,
                schema,
                name="vtna_codes",
                max_completion_tokens=max_tokens,
                with_call=True,
                key_extra={"attempt": 1},
            )
        results = {r["id"]: r for r in answer["results"]}
        for i, rec in enumerate(batch.iter_rows(named=True), start=1):
            r = results.get(i)
            row = {**rec, **base, "call_id": call.name}
            if r is None:
                row.update({f: None for f in rubric.fields})
                row["status"] = "missing_in_response"
            else:
                row.update(rubric.parse(r, rec["abstract"]))
            rows.append(row)
    except BudgetError:
        raise
    except UnknownOutcomeError:
        folder = client.folder_for(messages, schema, name="vtna_codes", max_completion_tokens=max_tokens)
        try:
            client.abandon(folder.name)
        except ValueError:
            pass
        rows = [{**rec, **base, "status": "unknown_outcome"} for rec in batch.iter_rows(named=True)]
    except (ResponseError, KeyError, TypeError, ValueError) as err:
        rows = [
            {**rec, **base, "status": f"invalid_response:{type(err).__name__}"} for rec in batch.iter_rows(named=True)
        ]
    return rows


def run(
    items: pl.DataFrame,
    rubric,
    cap: float,
    workers: int,
    purpose: str,
    batch: int = BATCH,
    checkpoint: Path = CHECKPOINT,
) -> tuple[list[dict], dict]:
    WORKDIR.mkdir(parents=True, exist_ok=True)
    client = Client(cap_usd=cap, workdir=WORKDIR, ledger=WORKDIR / "ledger", transport=transport)
    groups = batches(items, batch)
    evidence = getattr(rubric, "evidence", True)
    print(f"{items.height} rows, {sum(g.height for g in groups)} distinct texts, {len(groups)} calls", file=sys.stderr)
    out: list[dict] = []
    started = time.time()
    with cf.ThreadPoolExecutor(max_workers=workers) as pool:
        futures = [pool.submit(code_batch, client, g, rubric) for g in groups]
        for k, f in enumerate(cf.as_completed(futures), start=1):
            try:
                out.extend(f.result())
            except BudgetError as err:
                print(f"budget stop: {err}", file=sys.stderr)
                for g in futures:
                    g.cancel()
                break
            if k % 50 == 0:
                print(f"  {k}/{len(groups)} calls, spend {client.spend()}", file=sys.stderr)
            if k % 200 == 0 and not evidence:
                write_csv(out, checkpoint, ["archive_row", "year", "status", "news", "geography", "text_sha"])
    for r in out:
        r["annotation_purpose"] = purpose
    # texts coded once are joined back to every row that shares them
    by_sha = {r["text_sha"]: r for r in out}
    rows = []
    for rec in items.with_columns(
        pl.col("abstract").map_elements(text_sha, return_dtype=pl.Utf8).alias("text_sha")
    ).iter_rows(named=True):
        coded = by_sha.get(rec["text_sha"])
        if coded is None:
            continue
        rows.append({**coded, "archive_row": rec["archive_row"], "sample_id": rec["sample_id"], "year": rec["year"]})
    status = {}
    for r in rows:
        status[r["status"]] = status.get(r["status"], 0) + 1
    summary = {
        "purpose": purpose,
        "rows": len(rows),
        "calls": len(groups),
        "seconds": round(time.time() - started),
        "spend": client.spend(),
        "rates_usd_per_million": client.rates,
        "model": client.model,
        "prompt_sha": rubric.sha(),
        "definition_version": rubric.definition_version,
        "rubric": rubric.name,
        "status": status,
        "batch": batch,
        "workers": workers,
    }
    return rows, summary


def write_csv(rows: list[dict], path: Path, fields: list[str]) -> None:
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "wt", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=fields, extrasaction="ignore")
        w.writeheader()
        w.writerows(rows)


def update_manifest(stage: str, summary: dict) -> None:
    manifest = json.loads(MANIFEST.read_text()) if MANIFEST.exists() else {}
    manifest[stage] = summary
    MANIFEST.write_text(json.dumps(manifest, indent=1, sort_keys=True) + "\n")


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("stage", choices=["pilot", "sample", "years", "all", "notnews-pilot", "notnews-sample"])
    ap.add_argument("bounds", nargs="*", type=int)
    ap.add_argument("--cap", type=float, required=True)
    ap.add_argument("--workers", type=int, default=6)
    ap.add_argument("--batch", type=int, default=BATCH)
    ap.add_argument("--pilot", type=int, default=0, help="years stage: code a seeded random subset of this size only")
    ap.add_argument("--retry", action="store_true", help="all stage: re-code only the rows whose call timed out")
    args = ap.parse_args()
    frame = load_frame()
    provenance = ["call_id", "model", "prompt_sha", "definition_version", "annotation_purpose"]
    if args.stage.startswith("notnews"):
        rubric = NotnewsRubric()
        sampled = frame.filter(pl.col("sample_id").is_not_null()).sort(["year", "archive_row"])
        if args.stage == "notnews-pilot":
            items = sampled.sample(n=100, seed=20201001)
            rows, summary = run(items, rubric, args.cap, args.workers, "frozen_rubric_pilot")
            write_csv(
                rows,
                ROOT / "llm" / "pilot_notnews.csv",
                ["sample_id", "archive_row", "year", "channel", "status"] + rubric.fields + provenance + ["abstract"],
            )
        else:
            rows, summary = run(sampled, rubric, args.cap, args.workers, "frozen_rubric_sample")
            write_csv(
                rows,
                ROOT / "data" / "raw" / "llm_sample_codes_notnews.csv",
                ["sample_id", "archive_row", "year", "channel", "status"] + rubric.fields + provenance,
            )
        update_manifest(args.stage.replace("-", "_"), summary)
        print(json.dumps(summary, indent=1))
        return
    if args.stage == "pilot":
        rows, summary = run(pilot_items(frame), PaperRubric(True), args.cap, args.workers, "codebook_pilot")
        fields = (
            ["sample_id", "archive_row", "year", "channel", "status"]
            + MODEL_FIELDS
            + EVIDENCE_FIELDS
            + ["call_id", "model", "prompt_sha", "definition_version", "annotation_purpose", "abstract"]
        )
        write_csv(rows, ROOT / "llm" / "pilot.csv", fields)
    elif args.stage == "sample":
        rows, summary = run(
            frame.filter(pl.col("sample_id").is_not_null()),
            PaperRubric(True),
            args.cap,
            args.workers,
            "frozen_rubric_sample",
        )
        fields = (
            ["sample_id", "archive_row", "year", "channel", "status"]
            + MODEL_FIELDS
            + EVIDENCE_FIELDS
            + ["call_id", "model", "prompt_sha", "definition_version", "annotation_purpose"]
        )
        write_csv(rows, ROOT / "data" / "raw" / "llm_sample_codes.csv", fields)
    else:
        checkpoint = CHECKPOINT
        if args.stage == "years":
            lo, hi = args.bounds
            # The extension years are coded for the network evening news only, the population the estimates use.
            items = frame.filter(
                pl.col("year").is_between(lo, hi) & pl.col("channel").is_in(["ABC", "CBS", "NBC"]) & ~pl.col("special")
            )
            checkpoint = CHECKPOINT.with_name(f"llm_checkpoint_{lo}_{hi}.csv.gz")
            if args.pilot:
                items = items.sample(n=args.pilot, seed=20201001)
                rows, summary = run(
                    items,
                    PaperRubric(False),
                    args.cap,
                    args.workers,
                    "frozen_rubric_archive_pilot",
                    args.batch,
                    checkpoint,
                )
                fields = ["archive_row", "year", "channel", "text_kind", "status", "news", "geography", "abstract"]
                text = {r["archive_row"]: r for r in items.iter_rows(named=True)}
                write_csv(
                    [
                        {**r, **{k: text[r["archive_row"]][k] for k in ("channel", "text_kind", "abstract")}}
                        for r in rows
                    ],
                    ROOT / "llm" / f"pilot_{lo}_{hi}.csv",
                    fields,
                )
                update_manifest(f"years_{lo}_{hi}_pilot", summary)
                print(json.dumps(summary, indent=1))
                return
        elif args.retry:
            with gzip.open(LABELS, "rt", encoding="utf-8") as fh:
                timed_out = {int(r["archive_row"]) for r in csv.DictReader(fh) if r["status"] == "unknown_outcome"}
            items = frame.filter(pl.col("archive_row").is_in(timed_out))
            checkpoint = CHECKPOINT.with_name("llm_checkpoint_retry.csv.gz")
        else:
            items = frame
        rows, summary = run(
            items, PaperRubric(False), args.cap, args.workers, "frozen_rubric_archive", args.batch, checkpoint
        )
        fields = [
            "archive_row",
            "sample_id",
            "year",
            "status",
            "news",
            "geography",
            "call_id",
            "model",
            "prompt_sha",
            "definition_version",
            "annotation_purpose",
        ]
        existing = []
        if LABELS.exists():
            with gzip.open(LABELS, "rt", encoding="utf-8") as fh:
                existing = [r for r in csv.DictReader(fh)]
        # ids read back from the csv are strings and new ones are integers, so compare them as strings
        done = {str(r["archive_row"]) for r in rows}
        merged = [r for r in existing if r["archive_row"] not in done] + rows
        if len({str(r["archive_row"]) for r in merged}) != len(merged):
            raise RuntimeError("duplicate archive rows in the merged labels")
        merged.sort(key=lambda r: int(r["archive_row"]))
        write_csv(merged, LABELS, fields)
        summary["rows_in_file"] = len(merged)
    stage = f"years_{args.bounds[0]}_{args.bounds[1]}" if args.stage == "years" else args.stage
    update_manifest(f"{stage}_retry" if args.retry else stage, summary)
    print(json.dumps(summary, indent=1))


if __name__ == "__main__":
    main()
