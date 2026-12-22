"""Descriptive neighbourhood screens. All features are computed at the signal quarter."""

import json
from pathlib import Path

import numpy as np
import pandas as pd

BASE = Path(__file__).resolve().parent
DATA = BASE / "data"
GEO = {int(i): v for i, v in json.loads((DATA / "barris.json").read_text()).items()}
MIN_SALES = 30
STRATEGIES = {
    "price": "Lowest price",
    "growth": "Price momentum",
    "activity": "Volume growth",
    "gross": "High rent yield",
    "gap": "Below peers",
    "border": "Below neighbours",
}


def load():
    frame = pd.read_csv(DATA / "market.csv")
    frame.quarter = pd.PeriodIndex(frame.quarter, freq="Q")
    if frame.duplicated(["id", "quarter"]).any():
        raise ValueError("Duplicate area/period")
    return frame


def annual(name):
    df = pd.read_csv(DATA / f"{name}.csv", index_col="id")
    if name == "asks":
        # Source groups several barris, so those prices cannot be compared directly.
        df = df[~df.name.str.contains(r"\(\d+\)")]
    return df.drop(columns="name").T.rename(index=int)


def peer_gaps(group, extra=None):
    """Leave-one-out predictions from other areas with regularised district effects."""
    g = group[(group.id != 0) & (group.volume >= MIN_SALES)].dropna(
        subset=["price", "rent", "size"]
    )
    if len(g) < 30:
        return pd.Series(dtype=float)
    features = np.log(g[["rent", "size"]].to_numpy())
    districts = np.eye(10)[[GEO[i]["district"] - 1 for i in g.id]]
    x = np.column_stack((np.ones(len(g)), features, districts))
    y = np.log(g.price.to_numpy())
    # Only district coefficients are penalised. PRESS gives exact leave-one-out residuals.
    penalty = np.diag([0, 0, 0] + [4] * 10)
    if extra is not None:
        x = np.column_stack((x, extra))
        penalty = np.diag([0, 0, 0] + [4] * 10 + [10] * extra.shape[1])
    hat = x @ np.linalg.solve(x.T @ x + penalty, x.T)
    residual = (y - hat @ y) / (1 - hat.diagonal())
    return pd.Series(100 * np.expm1(residual), index=g.index)


def analyse(raw):
    dates = pd.period_range(raw.quarter.min(), raw.quarter.max(), freq="Q")
    ids = list(range(74))

    def matrix(col):
        return raw.pivot(index="quarter", columns="id", values=col).reindex(
            index=dates, columns=ids
        )

    def change(a):
        return (a / a.shift(4).replace(0, np.nan) - 1) * 100

    n = matrix("sales")
    volume = n.rolling(4).sum()
    cpi = matrix("cpi")

    def weighted(a):
        # If any positive-volume quarter is suppressed, suppress the whole window.
        return (a * n).where(n != 0, 0).rolling(4).sum() / volume.replace(0, np.nan)

    price = weighted(matrix("price"))
    rent = matrix("rent").rolling(4).mean()
    real = weighted(100 * matrix("price") / cpi)
    usable = price.where(volume >= MIN_SALES)
    border = pd.DataFrame(index=dates, columns=ids, dtype=float)
    for i, geo in GEO.items():
        nearby = usable[geo["adj"]]
        typical = nearby.median(axis=1).where(nearby.count(axis=1) >= 2)
        border[i] = 100 * (usable[i] / typical - 1)

    def align(table, years):
        result = table.reindex(index=years, columns=ids)
        result.index = dates
        return result

    # Annual offers only paired with the same year's Q4 trailing price.
    end_year = dates.year - (dates.quarter != 4).astype(int)
    ask = align(annual("asks"), end_year)
    sold = price[dates.quarter == 4].reindex(dates, method="ffill")
    stock = align(annual("stock"), dates.year)
    metrics = {
        "quarterPrice": matrix("price"),
        "quarterSales": n,
        "price": price,
        "size": weighted(matrix("size")),
        "volume": volume,
        "growth": change(price),
        "real": real,
        "realGrowth": change(real),
        "activity": change(volume),
        "rent": rent,
        "gross": 1200 * rent / price,
        "ask": ask,
        "spread": 100 * (ask / sold - 1),
        "turnover": 1000 * volume / stock,
        "border": border,
        "ipv": matrix("ipv").rolling(4).mean(),
    }
    result = pd.DataFrame({key: a.to_numpy().ravel() for key, a in metrics.items()})
    result.insert(0, "id", np.tile(ids, len(dates)))
    result.insert(0, "quarter", dates.repeat(len(ids)))
    result["gap"] = np.nan
    for _, group in result.groupby("quarter"):
        gaps = peer_gaps(group)
        result.loc[gaps.index, "gap"] = gaps
    return result


def selection(group):
    eligible = group[(group.id != 0) & (group.volume >= MIN_SALES)].dropna(
        subset=list(STRATEGIES)
    )
    if len(eligible) < 30:
        return {}
    k = len(eligible) // 5
    picks = {
        label: eligible.sort_values(
            [key, "id"], ascending=[key in ("price", "gap", "border"), True]
        )
        .id[:k]
        .tolist()
        for key, label in STRATEGIES.items()
    }
    return {"Barcelona": [0], "All eligible": eligible.id.tolist(), **picks}


def backtest(panel, lag=6):
    if lag < 5:
        raise ValueError("Allow time for publication")
    prices = panel.pivot(index="quarter", columns="id", values="price")
    records = []
    for q, group in panel.groupby("quarter"):
        if q.quarter != 4:
            continue
        picks = selection(group)
        # Exposures are selected before observing either entry or exit outcomes.
        for years in (3, 5):
            start = q + lag
            end = start + 4 * years
            if end > prices.index.max():
                continue
            returns = 100 * (prices.loc[end] / prices.loc[start] - 1)
            for name, ids in picks.items():
                sample = returns.loc[ids]
                records.append(
                    {
                        "signal": str(q),
                        "entry": str(start),
                        "exit": str(end),
                        "years": years,
                        "strategy": name,
                        "selected": len(ids),
                        "observed": int(sample.count()),
                        "gain": sample.mean(),
                        "excess": sample.mean() - returns[0],
                        "ids": ids,
                    }
                )
    return pd.DataFrame(records)
