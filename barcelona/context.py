"""Descriptive cross-sectional comparison, kept separate from historical signals."""

import numpy as np
import pandas as pd

from model import DATA, GEO, MIN_SALES, peer_gaps

# Fixed approximate units keep the L2 penalty independent of the held-out area.
SCALES = {
    "income": 5000,
    "employment": 5,
    "populationChange": 5,
    "completions": 5,
    "builtYear": 25,
    "metro": 250,
    "centre": 2,
    "lift": 20,
}


def context_gaps(group):
    eligible = group[(group.volume >= MIN_SALES) & (group.id != 0)].dropna(
        subset=["rent", "size", "price", *SCALES]
    )
    if len(eligible) < 30:
        return pd.Series(dtype=float)
    x = eligible[list(SCALES)].to_numpy() / np.array(list(SCALES.values()))
    x -= x.mean(axis=0)  # translation is absorbed by the unpenalised intercept
    return peer_gaps(eligible, x)


def enrich(panel):
    pop = pd.read_csv(DATA / "population.csv", index_col="id").T.rename(index=int)
    completions = pd.read_csv(DATA / "completions.csv", index_col="district").T.rename(
        index=int
    )
    district = {i: g["district"] for i, g in GEO.items()}
    district_pop = pop.T.groupby(district).sum().T
    rate = 1000 * completions.rolling(3).sum() / district_pop.shift(-1)
    ist = pd.read_csv(DATA / "income.csv").set_index(["year", "id"])
    stock = pd.read_csv(DATA / "built2018.csv", index_col="id")
    stock.loc[stock["sample"] < 30, ["builtYear", "metro", "centre", "lift"]] = np.nan
    out = []
    for q, g in panel.groupby("quarter"):
        year = q.year - int(q.quarter == 1)
        g = g.copy()
        g["populationYear"] = year
        g["populationChange"] = g.id.map(
            100 * (pop.loc[year] / pop.loc[year - 2] - 1)
            if year - 2 in pop.index
            else {}
        )
        g["completions"] = g.id.map(district).map(rate.loc[year - 1])
        g["incomeYear"] = year - 2 if year - 2 in ist.index.levels[0] else np.nan
        for key in ["income", "employment"]:
            g[key] = g.id.map(
                ist.loc[year - 2, key] if year - 2 in ist.index.levels[0] else {}
            )
        for key in stock:
            g[key] = g.id.map(stock[key]) if q.year >= 2024 else np.nan
        g["contextGap"] = context_gaps(g)
        out.append(g)
    return pd.concat(out)


def comparison(panel):
    common = panel.dropna(subset=["contextGap", "gap"])
    errors = (1 / (1 + common[["gap", "contextGap"]] / 100) - 1).abs() * 100
    report = errors.groupby(common.quarter).mean()
    report["areas"] = common.groupby("quarter").size()
    return report.rename(columns={"gap": "baseline_mape", "contextGap": "context_mape"})
