"""Code sampled moments of network evening news from Internet Archive closed captions.

Usage (from llm/):
  uv run python caption_annotate.py fetch
  uv run python caption_annotate.py pilot --cap 1
  uv run python caption_annotate.py all --cap 5
  uv run python caption_annotate.py notnews --cap 5
  uv run python caption_annotate.py retest --cap 5

Each sampled moment (caption_sample.py) is a second of a recorded newscast. The broadcast's archive page holds its
captions as one block per minute; the moment's block gets a marker at the word whose position matches the second,
and the model codes the story on air at the marker under the paper's scheme (measurement.py). The pilot codes 240
moments from 2012 and 2019 with 0, 1 and 2 minutes of context on each side and with the whole broadcast, to find how
little text is needed; it settled on one minute each side. `all` codes every sampled moment that way; `notnews` codes
the story moments again under notnews's two-axis rubric; `retest` sends 300 story moments again as new requests to
measure how often the model repeats itself. Pages are fetched with archive_news_cc into data/derived/captions; calls
are cached and counted against their own ledger in data/derived/muse_captions.
"""

from __future__ import annotations

import argparse
import concurrent.futures as cf
import gzip
import itertools
import json
import sys
import time
from pathlib import Path

import polars as pl
from archive_news_cc.fetch import fetch_all
from bs4 import BeautifulSoup

sys.path.insert(0, str(Path(__file__).resolve().parent))
from museclient import BudgetError, Client, ResponseError, UnknownOutcomeError  # noqa: E402
from notnews import measurement as notnews_measurement  # noqa: E402

from annotate import NotnewsRubric, alnum, transport, update_manifest, write_csv  # noqa: E402
from measurement import (  # noqa: E402
    CAPTION_NOTNEWS_RULES,
    DEFINITION_VERSION,
    caption_prompt_sha,
    caption_prompt_text,
    caption_response_schema,
)

ROOT = Path(__file__).resolve().parents[1]
SAMPLE = ROOT / "data" / "raw" / "captions_sample.csv.gz"
CACHE = ROOT / "data" / "derived" / "captions"
WORKDIR = ROOT / "data" / "derived" / "muse_captions"
MARKER = "⟦HERE⟧"
PILOT_YEARS = (2012, 2019)
PILOT_PER_YEAR = 120
PILOT_SEED = 20261030
# minutes of context on each side; None is the whole broadcast
CONTEXTS = {"k0": 0, "k1": 1, "k2": 2, "all": None}
BATCH = {"k0": 30, "k1": 20, "k2": 12, "all": 2}
FIELDS = ["kind", "story", "excerpt", "news", "geography"]
CONTEXT = 1
CODES = ROOT / "data" / "raw" / "captions_codes.csv.gz"
CODES_NOTNEWS = ROOT / "data" / "raw" / "captions_codes_notnews.csv.gz"
RETEST = ROOT / "data" / "raw" / "captions_retest.csv.gz"
CHECKPOINT = ROOT / "data" / "derived" / "captions_checkpoint.csv.gz"
RETEST_N = 300
SAMPLE_FIELDS = ["moment_id", "stratum", "network", "year", "daytype", "aired", "identifier", "minute", "second"]
PROVENANCE = ["call_id", "model", "prompt_sha", "definition_version"]


class CaptionNotnewsRubric(NotnewsRubric):
    """notnews's two-axis rubric, with its text and validator from the package, applied to the story at the marker."""

    def prompt(self) -> str:
        return "\n".join([notnews_measurement.rubric_prompt(), CAPTION_NOTNEWS_RULES])

    def parse(self, item: dict, text: str) -> dict:
        return super().parse(item, text.replace(MARKER, " "))


def blocks(identifier: str) -> list[str]:
    """The broadcast's caption text, one string per minute, in order (the selector archive_news_cc parses)."""
    with gzip.open(CACHE / "html" / f"{identifier}.html.gz", "rb") as fh:
        soup = BeautifulSoup(fh.read(), "html.parser")
    return [div.get_text(" ", strip=True) for div in soup.select("div.snipin.nosel")]


def window(minutes: list[str], minute: int, second: int, k: int | None) -> str | None:
    """Captions from `k` minutes before to `k` after the moment, the marker placed in proportion to the second."""
    if minute >= len(minutes) or not minutes[minute]:
        return None
    words = minutes[minute].split()
    at = round(len(words) * second / 60)
    marked = " ".join(words[:at] + [MARKER] + words[at:])
    lo, hi = (0, len(minutes)) if k is None else (max(0, minute - k), min(len(minutes), minute + k + 1))
    return " ".join(m for m in minutes[lo:minute] + [marked] + minutes[minute + 1 : hi] if m)


def code_batch(client: Client, batch: list[dict], key_extra: dict | None = None) -> list[dict]:
    listing = "\n".join(f"{i}\t{m['text']}" for i, m in enumerate(batch, start=1))
    messages = [{"role": "system", "content": caption_prompt_text()}, {"role": "user", "content": listing}]
    schema = caption_response_schema()
    base = {"model": client.model, "prompt_sha": caption_prompt_sha(), "definition_version": DEFINITION_VERSION}
    try:
        try:
            answer, call = client.complete(
                messages, schema, name="caption_codes", max_completion_tokens=8000, with_call=True, key_extra=key_extra
            )
        except ResponseError:
            answer, call = client.complete(
                messages,
                schema,
                name="caption_codes",
                max_completion_tokens=8000,
                with_call=True,
                key_extra={**(key_extra or {}), "attempt": 1},
            )
    except BudgetError:
        raise
    except UnknownOutcomeError:
        folder = client.folder_for(
            messages, schema, name="caption_codes", max_completion_tokens=8000, key_extra=key_extra
        )
        try:
            client.abandon(folder.name)
        except ValueError:
            pass
        return [{**m, **base, "status": "unknown_outcome"} for m in batch]
    except (ResponseError, KeyError, TypeError, ValueError) as err:
        return [{**m, **base, "status": f"invalid_response:{type(err).__name__}"} for m in batch]
    results = {r["id"]: r for r in answer["results"]}
    rows = []
    for i, m in enumerate(batch, start=1):
        r = results.get(i)
        row = {**m, **base, "call_id": call.name}
        if r is None:
            rows.append({**row, "status": "missing_in_response"})
            continue
        row.update({f: r.get(f) for f in FIELDS})
        if r["kind"] != "story":
            row["status"] = "not_story"
        elif not (r["news"] and r["geography"]):
            row["status"] = "insufficient_evidence"
        elif r["excerpt"] and alnum(r["excerpt"]) not in alnum(m["text"].replace(MARKER, "")):
            row["status"] = "excerpt_not_in_text"
        else:
            row["status"] = "classified"
        rows.append(row)
    return rows


def notnews_batch(
    client: Client, batch: list[dict], rubric: CaptionNotnewsRubric, key_extra: dict | None = None
) -> list[dict]:
    listing = "\n".join(f"{i}\t{m['text']}" for i, m in enumerate(batch, start=1))
    messages = [{"role": "system", "content": rubric.prompt()}, {"role": "user", "content": listing}]
    schema = rubric.schema()
    base = {"model": client.model, "prompt_sha": rubric.sha(), "definition_version": rubric.definition_version}
    try:
        answer, call = client.complete(
            messages, schema, name="caption_notnews", max_completion_tokens=12000, with_call=True, key_extra=key_extra
        )
    except BudgetError:
        raise
    except UnknownOutcomeError:
        folder = client.folder_for(
            messages, schema, name="caption_notnews", max_completion_tokens=12000, key_extra=key_extra
        )
        try:
            client.abandon(folder.name)
        except ValueError:
            pass
        return [{**m, **base, "status": "unknown_outcome"} for m in batch]
    except (ResponseError, KeyError, TypeError, ValueError) as err:
        return [{**m, **base, "status": f"invalid_response:{type(err).__name__}"} for m in batch]
    results = {r["id"]: r for r in answer["results"]}
    rows = []
    for i, m in enumerate(batch, start=1):
        r = results.get(i)
        row = {**m, **base, "call_id": call.name}
        rows.append({**row, "status": "missing_in_response"} if r is None else {**row, **rubric.parse(r, m["text"])})
    return rows


def code(
    moments: list[dict], cap: float, workers: int, size: int, batch_fn=None, checkpoint: Path | None = None
) -> tuple[list[dict], dict]:
    WORKDIR.mkdir(parents=True, exist_ok=True)
    client = Client(cap_usd=cap, workdir=WORKDIR, ledger=WORKDIR / "ledger", transport=transport)
    batch_fn = batch_fn or code_batch
    # Batches never cross a stratum, so coding strata as their pages arrive reuses earlier calls from the cache.
    groups = []
    for _, members in itertools.groupby(moments, key=lambda m: m["stratum"]):
        members = list(members)
        groups += [members[i : i + size] for i in range(0, len(members), size)]
    print(f"{len(moments)} moments, {len(groups)} calls", file=sys.stderr)
    out: list[dict] = []
    started = time.time()
    with cf.ThreadPoolExecutor(max_workers=workers) as pool:
        futures = [pool.submit(batch_fn, client, g) for g in groups]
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
                if checkpoint:
                    write_csv(out, checkpoint, SAMPLE_FIELDS + ["status"] + FIELDS)
    status: dict[str, int] = {}
    for r in out:
        status[r["status"]] = status.get(r["status"], 0) + 1
    summary = {
        "rows": len(out),
        "calls": len(groups),
        "seconds": round(time.time() - started),
        "spend": client.spend(),
        "model": client.model,
        "prompt_sha": caption_prompt_sha(),
        "definition_version": DEFINITION_VERSION,
        "status": status,
        "batch": size,
    }
    return sorted(out, key=lambda r: r["moment_id"]), summary


def pilot(cap: float, workers: int) -> None:
    sample = pl.read_csv(SAMPLE)
    chosen = pl.concat(
        sample.filter(pl.col("year") == y).sample(n=PILOT_PER_YEAR, seed=PILOT_SEED + y) for y in PILOT_YEARS
    ).sort("moment_id")
    ids = chosen["identifier"].to_list()
    summary = fetch_all(ids, meta_dir=CACHE / "meta", html_dir=CACHE / "html", max_workers=2, min_interval=1.0)
    print(f"fetched {summary.fetched}, cached {summary.skipped}, failed {len(summary.failed)}", file=sys.stderr)
    rows, runs = [], {}
    for name, k in CONTEXTS.items():
        moments = []
        for m in chosen.iter_rows(named=True):
            text = window(blocks(m["identifier"]), m["minute"], m["second"], k)
            if text is None:
                rows.append({**m, "context": name, "status": "no_caption"})
            else:
                moments.append({**m, "context": name, "text": text, "words": len(text.split())})
        coded, runs[name] = code(moments, cap, workers, BATCH[name])
        rows.extend(coded)
        print(f"{name}: {runs[name]['status']}, spend {runs[name]['spend']}", file=sys.stderr)
    fields = (
        ["moment_id", "stratum", "year", "network", "aired", "identifier", "minute", "second", "context", "words"]
        + ["status"]
        + FIELDS
        + ["call_id", "model", "prompt_sha", "text"]
    )
    write_csv(rows, ROOT / "llm" / "pilot_captions.csv", fields)
    update_manifest("captions_pilot", runs)
    print(json.dumps({k: v["spend"] for k, v in runs.items()}, indent=1))


def windows(sample: pl.DataFrame) -> tuple[list[dict], list[dict]]:
    """Moments with their caption window, and the moments that fall on a minute with no captions."""
    coded, empty = [], []
    for m in sample.iter_rows(named=True):
        base = {f: m[f] for f in SAMPLE_FIELDS}
        page = CACHE / "html" / f"{m['identifier']}.html.gz"
        text = window(blocks(m["identifier"]), m["minute"], m["second"], CONTEXT) if page.exists() else None
        if text is None:
            empty.append({**base, "status": "no_caption" if page.exists() else "no_page"})
        else:
            coded.append({**base, "text": text, "words": len(text.split())})
    return coded, empty


def complete_strata(sample: pl.DataFrame) -> pl.DataFrame:
    """The strata whose every broadcast page has been fetched."""
    have = {p.name.removesuffix(".html.gz") for p in (CACHE / "html").glob("*.html.gz")}
    sample = sample.with_columns(pl.col("identifier").is_in(list(have)).alias("fetched"))
    done = sample.group_by("stratum").agg(pl.col("fetched").all()).filter(pl.col("fetched"))["stratum"]
    return sample.filter(pl.col("stratum").is_in(done.to_list())).drop("fetched")


def code_all(cap: float, workers: int, retry: bool, partial: bool) -> None:
    sample = pl.read_csv(SAMPLE).sort("moment_id")
    if partial:
        sample = complete_strata(sample)
        print(f"{sample['stratum'].n_unique()} complete strata", file=sys.stderr)
    moments, empty = windows(sample)
    if retry:
        with gzip.open(CODES, "rt") as fh:
            old = pl.read_csv(fh, infer_schema_length=0)
        redo = set(old.filter(pl.col("status").is_in(["unknown_outcome", "missing_in_response"]))["moment_id"])
        redo |= set(old.filter(pl.col("status").str.starts_with("invalid_response"))["moment_id"])
        moments = [m for m in moments if str(m["moment_id"]) in redo]
    # A retried batch has the same text as the failed one, so it is sent as a new request rather than read from cache.
    batch_fn = (lambda c, b: code_batch(c, b, key_extra={"retry": 1})) if retry else None
    # Retries go in pairs: a provider content filter rejects a whole batch over one caption, so small batches keep
    # the loss to the caption that trips it.
    size = 2 if retry else BATCH["k1"]
    rows, summary = code(moments, cap, workers, size, batch_fn=batch_fn, checkpoint=CHECKPOINT)
    if retry:
        done = {r["moment_id"] for r in rows}
        keep = [r for r in old.to_dicts() if int(r["moment_id"]) not in done]
        rows = keep + rows
    else:
        rows = rows + empty
    rows.sort(key=lambda r: int(r["moment_id"]))
    if len({r["moment_id"] for r in rows}) != len(rows) or (not retry and len(rows) != sample.height):
        raise RuntimeError("caption codes do not match the sample one to one")
    fields = SAMPLE_FIELDS + ["words", "status"] + FIELDS + PROVENANCE
    if partial:
        write_csv(rows, ROOT / "data" / "derived" / "captions_codes_partial.csv.gz", fields)
        print(json.dumps(summary, indent=1))
        return
    write_csv(rows, CODES, fields)
    update_manifest("captions_all_retry" if retry else "captions_all", summary)
    print(json.dumps(summary, indent=1))


def story_moments() -> list[dict]:
    with gzip.open(CODES, "rt") as fh:
        codes = pl.read_csv(fh, infer_schema_length=0)
    stories = set(codes.filter(pl.col("kind") == "story")["moment_id"].cast(pl.Int64))
    moments, _ = windows(pl.read_csv(SAMPLE).filter(pl.col("moment_id").is_in(list(stories))).sort("moment_id"))
    return moments


# Statuses a retry leaves alone; insufficient_evidence is the rubric's answer, not a failed call.
notnews_final = ["classified", "discordant", "insufficient_evidence"]


def code_notnews(cap: float, workers: int, retry: bool) -> None:
    rubric = CaptionNotnewsRubric()
    moments = story_moments()
    if not retry:
        rows, summary = code(moments, cap, workers, BATCH["k1"], batch_fn=lambda c, b: notnews_batch(c, b, rubric))
    else:
        with gzip.open(CODES_NOTNEWS, "rt") as fh:
            old = pl.read_csv(fh, infer_schema_length=0)
        redo = set(old.filter(~pl.col("status").is_in(notnews_final))["moment_id"])
        moments = [m for m in moments if str(m["moment_id"]) in redo]
        rows, summary = code(
            moments, cap, workers, 2, batch_fn=lambda c, b: notnews_batch(c, b, rubric, key_extra={"retry": 1})
        )
        done = {r["moment_id"] for r in rows}
        rows += [r for r in old.to_dicts() if int(r["moment_id"]) not in done]
    rows.sort(key=lambda r: int(r["moment_id"]))
    write_csv(rows, CODES_NOTNEWS, SAMPLE_FIELDS + ["status"] + rubric.fields + PROVENANCE)
    update_manifest("captions_notnews", {**summary, "prompt_sha": rubric.sha(), "rubric": rubric.name})
    print(json.dumps(summary, indent=1))


def retest(cap: float, workers: int) -> None:
    """The same windows sent again as new requests, in a different batch order, so neither the cache nor the
    neighbouring items in a batch are shared with the first run."""
    moments = pl.DataFrame(story_moments()).sample(n=RETEST_N, seed=PILOT_SEED, shuffle=True).to_dicts()

    rows, summary = code(
        moments, cap, workers, BATCH["k1"], batch_fn=lambda c, b: code_batch(c, b, key_extra={"retest": 1})
    )
    rows.sort(key=lambda r: r["moment_id"])
    write_csv(rows, RETEST, SAMPLE_FIELDS + ["status"] + FIELDS + PROVENANCE)
    update_manifest("captions_retest", summary)
    print(json.dumps(summary, indent=1))


def fetch(refresh: bool) -> None:
    """Every sampled broadcast's page; failures go to data/derived/captions/fetch_failures.jsonl."""
    ids = pl.read_csv(SAMPLE)["identifier"].unique(maintain_order=True).to_list()
    summary = fetch_all(
        ids, meta_dir=CACHE / "meta", html_dir=CACHE / "html", max_workers=2, min_interval=1.0, refresh=refresh
    )
    print(f"fetched {summary.fetched}, cached {summary.skipped}, failed {len(summary.failed)}", file=sys.stderr)


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("stage", choices=["fetch", "pilot", "all", "notnews", "retest"])
    ap.add_argument("--cap", type=float)
    ap.add_argument("--workers", type=int, default=6)
    ap.add_argument("--refresh", action="store_true", help="fetch stage: download pages again")
    ap.add_argument("--retry", action="store_true", help="all and notnews stages: re-code moments whose call failed")
    ap.add_argument("--partial", action="store_true", help="all stage: code only strata whose pages are all fetched")
    args = ap.parse_args()
    if args.stage == "fetch":
        fetch(args.refresh)
    elif args.stage == "pilot":
        pilot(args.cap, args.workers)
    elif args.stage == "all":
        code_all(args.cap, args.workers, args.retry, args.partial)
    elif args.stage == "notnews":
        code_notnews(args.cap, args.workers, args.retry)
    else:
        retest(args.cap, args.workers)


if __name__ == "__main__":
    main()
