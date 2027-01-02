# /// script
# requires-python = ">=3.13"
# dependencies = ["gp-match", "polars>=1.30", "preclink", "pyyaml>=6"]
#
# [tool.uv.sources]
# gp-match = { git = "https://github.com/in-rolls/gp_match", tag = "v0.3.0" }
# preclink = { git = "https://github.com/finite-sample/preclink", rev = "5a73d328d7db5b67d509a734c9a6386e10eef621" }
# ///
"""Link the panchayats in the MNREGA reports to election seats.

Blocks. The sources name districts and blocks differently (Allahabad, Prayagraj), and
some were split after 2010. So each election block is paired with the MNREGA blocks that
hold its panchayats, judged by the panchayat names the two share.

Split blocks. When a block was split, MNREGA booked a panchayat's work under the old
block before the split and the new one after it, in two rows. Two rows with one name in
the same group of blocks are one panchayat if no year has data in both.

Names. gp_match compares them, and each must be the other's clear best. There is no
second fact to check a name with, so the cutoff is above gp_match's default.

    uv run scripts/01_data/07_link_mnrega.py

Writes gp_links.parquet, block_links.csv and gp_links_to_review.csv to data/mnrega/.
"""

import hashlib
import os
import re
from collections import Counter, defaultdict
from multiprocessing import Pool
from pathlib import Path

import gp_match
import polars as pl
import yaml

MNREGA = Path("data/mnrega")
NAME_SHARE = 0.65
# The MNREGA block sharing most names with an election block always counts. Another
# counts if it shares this much of the smaller block, as the parts of a split block do.
BLOCK_SHARE, BLOCK_SHARED = 0.3, 4
DEVANAGARI = re.compile("[\u0900-\u097f]")
DONE = "total_comp_project_"


def rajasthan_seats():
    manifest = yaml.safe_load(Path("data/manifest.yaml").read_text())
    source = manifest["upstream"]["local_elections_rajasthan"]
    file = "data/release/sarpanch_source_records.parquet"
    cache = Path(os.environ.get("INDIA_DATA_HOME", manifest["cache_dir"]))
    path = cache.expanduser() / "local_elections_rajasthan" / source["ref"] / file
    if hashlib.sha256(path.read_bytes()).hexdigest() != source["files"][file]:
        raise ValueError(f"{path} does not match data/manifest.yaml")
    return pl.read_parquet(path).select(
        "year",
        key="source_id",
        district="district_std",
        block="samiti_std",
        name="gp_std",
    )


def elections():
    """(state as MNREGA prints it, election year, seats)."""
    raj = rajasthan_seats()
    up = pl.read_parquet("data/up/up_05_10.parquet").select(
        key="key_2010",
        district="district_name_eng_2010",
        block="block_name_eng_2010",
        name="gp_name_fin_2010",
    )
    yield "UTTAR PRADESH", 2010, up
    for year in (2010, 2015, 2020):
        yield "RAJASTHAN", year, raj.filter(pl.col("year") == year).drop("year")


def consonants(name):
    """A name's consonants, with those that spelling varies on made alike."""
    text = gp_match.letters(gp_match.clean(name or "")).lower()
    for a, b in (("w", "v"), ("z", "j"), ("ph", "f"), ("q", "k"), ("h", "")):
        text = text.replace(a, b)
    return re.sub(r"(.)\1+", r"\1", re.sub("[aeiouy]", "", text))


def names_by_block(rows):
    found = defaultdict(set)
    for district, block, name in rows.select("district", "block", "name").iter_rows():
        text = consonants(name)
        if len(text) >= 3:
            found[district, block].add(text)
    return found


def pair_blocks(seats, works):
    """Election and MNREGA blocks that share panchayat names. A name many blocks have
    counts for less when ranking them."""
    left, right = names_by_block(seats), names_by_block(works)
    holders = defaultdict(list)
    for block, names in right.items():
        for name in names:
            holders[name].append(block)
    rows = []
    for block, names in left.items():
        weight = Counter()
        for name in names:
            for other in holders[name]:
                weight[other] += len(holders[name]) ** -0.5
        for rank, (other, _) in enumerate(weight.most_common(4)):
            shared = len(names & right[other])
            share = shared / min(len(names), len(right[other]))
            if rank == 0 or (share >= BLOCK_SHARE and shared >= BLOCK_SHARED):
                rows.append((*block, *other, shared, round(share, 3)))
    columns = ["district", "block", "mnrega_district", "mnrega_block"]
    return pl.DataFrame(rows, schema=[*columns, "shared", "share"], orient="row")


def groups(blocks):
    """{block: group} for each side, joining blocks that are paired."""
    parent = {}

    def root(x):
        while parent.setdefault(x, x) != x:
            x = parent[x]
        return x

    for d, b, md, mb, *_ in blocks.iter_rows():
        parent[root(("election", d, b))] = root(("mnrega", md, mb))
    return {x: root(x) for x in parent}


def join_split(rows, years):
    """One entry per panchayat: (key of the earlier row, key of the later one or None,
    block heading, name)."""
    by_name = defaultdict(list)
    for r in rows:
        by_name[" ".join(r["name"].lower().split())].append(r)
    found = []
    for same in by_name.values():
        active = [{y for y in years if r[f"{DONE}{y}"] is not None} for r in same]
        if len(same) == 2 and all(active) and not active[0] & active[1]:
            old, new = sorted(same, key=lambda r: min(active[same.index(r)]))
            found.append(
                (old["state_key"], new["state_key"], old["block"], old["name"])
            )
        else:
            found += [(r["state_key"], None, r["block"], r["name"]) for r in same]
    return found


def score(job):
    """Scored pairs inside one group of blocks, whatever script each name is in."""
    sides, script = [], {}
    for rows in job:
        named = gp_match.read_names((k, block, n, {}) for k, block, n in rows)
        sides.append({k: n for k, n in named.items() if n.words})
        for k, _, n in rows:
            script[k] = "hindi" if DEVANAGARI.search(n) else "english"
    left, right = sides
    pairs = defaultdict(list)
    for a in left:
        for b in right:
            pairs[script[a], script[b]].append((a, b))
    tables = [gp_match.score_pairs([], left, right, "hindi_hindi")]
    for (x, y), some in pairs.items():
        if (x, y) == ("english", "hindi"):
            flipped = gp_match.score_pairs(
                [(b, a) for a, b in some], right, left, "hindi_english"
            )
            flipped = flipped.rename({"left": "right", "right": "left"})
            tables.append(flipped.select(tables[0].columns))
        else:
            tables.append(gp_match.score_pairs(some, left, right, f"{x}_{y}"))
    return pl.concat(tables)


def link(state, year, seats, works, years, pool):
    works = works.filter(pl.col("state") == state)
    blocks = pair_blocks(seats, works)
    group = groups(blocks)
    left, right = defaultdict(list), defaultdict(list)
    for key, d, b, n in seats.drop_nulls("name").iter_rows():
        if ("election", d, b) in group:
            left[group["election", d, b]].append((key, f"{d} {b}", n))
    for r in works.iter_rows(named=True):
        if ("mnrega", r["district"], r["block"]) in group:
            right[group["mnrega", r["district"], r["block"]]].append(r)
    later, jobs = {}, []
    for g, rows in left.items():
        joined = join_split(right[g], years)
        later |= {old: new for old, new, _, _ in joined}
        jobs.append((rows, [(old, block, n) for old, _, block, n in joined]))
    scored = pl.concat(pool.map(score, jobs, chunksize=4))
    found = (
        gp_match.decide(scored, NAME_SHARE)
        .rename({"left": "election_key", "right": "state_key"})
        .join(seats.select(election_key="key", gp="name"), on="election_key")
        .join(
            works.select("state_key", "district", "block", mnrega_gp="name"),
            on="state_key",
        )
        .select(
            pl.lit(state).alias("state"),
            pl.lit(year).alias("election_year"),
            "election_key",
            "gp",
            "state_key",
            pl.col("state_key")
            .replace_strict(later, return_dtype=pl.String)
            .alias("state_key_after_split"),
            "district",
            "block",
            "mnrega_gp",
            pl.col("name_share").round(3),
            "review_reason",
        )
        .sort("election_key", "state_key")
    )
    links = found.filter(pl.col("review_reason").is_null()).drop("review_reason")
    hidden = gp_match.hold_out(scored, NAME_SHARE)
    split = links["state_key_after_split"].is_not_null().sum()
    print(
        f"{state} {year}: {links.height:,} of {seats.height:,} seats linked "
        f"({split:,} in a block split later). With half the panchayats hidden, "
        f"{hidden['wrong'] / hidden['links']:.1%} of links were wrong."
    )
    blocks = blocks.select(
        pl.lit(state).alias("state"), pl.lit(year).alias("election_year"), pl.all()
    )
    return links, found.filter(pl.col("review_reason").is_not_null()), blocks


def main():
    r6 = pl.scan_parquet(MNREGA / "mnrega_r6.parquet")
    done = [c for c in r6.collect_schema() if re.fullmatch(DONE + r"\d{4}", c)]
    works = r6.select(
        "state_key", "state", "district", "block", *done, name="panchayat"
    ).collect()
    years = [int(c[-4:]) for c in done]
    with Pool(6) as pool:
        built = [link(*e, works, years, pool) for e in elections()]
    links, review, blocks = (pl.concat(tables) for tables in zip(*built, strict=True))
    order = ["state", "election_year"]
    links.sort(*order, maintain_order=True).write_parquet(MNREGA / "gp_links.parquet")
    review.write_csv(MNREGA / "gp_links_to_review.csv")
    blocks.sort(*order, "district", "block").write_csv(MNREGA / "block_links.csv")


if __name__ == "__main__":
    main()
