"""Reproduce the Idescat and 2018 built-environment feature snapshots (optional)."""

import hashlib
import json
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
DATA = ROOT / "data"
CACHE = ROOT / ".cache"
IST = "https://api.idescat.cat/taules/v2/ist/14075/15023/mun/data?MUN=080193&YEAR=*&lang=es"
SALE = "https://raw.githubusercontent.com/paezha/idealista18/e9ef80618f8a9cc28f672ac138f298bbd519918e/data/Barcelona_Sale.rda"


def fetch(name, url, expected=None):
    from urllib.request import urlopen

    dest = CACHE / name
    if not dest.exists():
        with urlopen(url, timeout=90) as r:
            payload = r.read()
        if expected and hashlib.sha256(payload).hexdigest() != expected:
            raise ValueError(f"Check revised input for {name}")
        dest.write_bytes(payload)
    if expected and hashlib.sha256(dest.read_bytes()).hexdigest() != expected:
        raise ValueError(name)
    return dest


def socioeconomic():
    doc = json.loads(fetch("ist.json", IST).read_bytes())
    if doc["id"] != ["YEAR", "MUN", "NEIGH_BCN", "CONCEPT"]:
        raise ValueError("Check Idescat axes")

    def axis(k):
        return doc["dimension"][k]["category"]["index"]

    assert axis("MUN") == ["080193"]
    assert axis("NEIGH_BCN") == [f"{i:02}" for i in range(1, 74)] + ["TOTAL"]
    values = np.asarray(doc["value"], dtype=float).reshape(doc["size"])
    rows = []
    for j, y in enumerate(axis("YEAR")):
        if not 2015 <= int(y) <= 2024:
            continue
        for i, k in enumerate(axis("NEIGH_BCN")):
            inc = values[j, 0, i, axis("CONCEPT").index("AVER_INC_EUR")]
            employed = values[j, 0, i, axis("CONCEPT").index("POP_EMP_PERC")]
            rows.append([int(y), 0 if k == "TOTAL" else int(k), inc, employed])
    df = pd.DataFrame(rows, columns=["year", "id", "income", "employment"])
    assert len(df) == 740 and df.income.dropna().gt(0).all()
    df.to_csv(DATA / "income.csv", index=False)


def built():
    import rdata
    import shapely

    path = fetch(
        "Barcelona_Sale.rda",
        SALE,
        "b296bac84123d7365d417bb31e1e0a7ead7debed07fe37df87c2bc848c390c97",
    )
    d = rdata.read_rda(path)["Barcelona_Sale"]
    info = json.loads((DATA / "sources.json").read_text())["map.json"]
    features = json.loads(fetch("map.json", info["url"], info["sha256"]).read_bytes())[
        "features"
    ]
    # Coordinates are deliberately approximate. Use only coarse summaries.
    d = d[d.BUILTTYPEID_1 == 0].copy()
    d["id"] = 0
    for feat in features:
        geom = shapely.geometry.shape(feat["geometry"])
        inside = shapely.contains_xy(
            geom, d.LONGITUDE.to_numpy(float), d.LATITUDE.to_numpy(float)
        )
        d.loc[inside, "id"] = int(feat["properties"]["BARRI"])
    # Suppress ambiguous cross-boundary matches and weight each asset once.
    g = d.groupby("ASSETID", observed=True)
    one = g[
        [
            "CADCONSTRUCTIONYEAR",
            "DISTANCE_TO_METRO",
            "DISTANCE_TO_CITY_CENTER",
            "HASLIFT",
            "id",
        ]
    ].median()
    one = one[(one.id > 0) & (g.id.nunique() == 1)].copy()
    one.id = one.id.astype(int)
    agg = one.groupby("id").agg(
        sample=("id", "size"),
        builtYear=("CADCONSTRUCTIONYEAR", "median"),
        metro=("DISTANCE_TO_METRO", "median"),
        centre=("DISTANCE_TO_CITY_CENTER", "median"),
        lift=("HASLIFT", "mean"),
    )
    agg.metro *= 1000
    agg.lift *= 100
    agg.round(3).to_csv(DATA / "built2018.csv")


if __name__ == "__main__":
    CACHE.mkdir(exist_ok=True)
    socioeconomic()
    built()
