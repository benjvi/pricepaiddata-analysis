"""python build.py writes a portable HTML explorer and three CSV exports."""

import argparse
import json
from pathlib import Path

import pandas as pd

from context import comparison, enrich
from listings import observations
from model import BASE, GEO, analyse, backtest, load


def build(target, watchlist=None):
    panel = analyse(load())
    results = pd.concat(
        [backtest(panel, lag).assign(delay=lag - 4) for lag in (5, 6, 8)]
    )
    target.mkdir(exist_ok=True, parents=True)
    results.round(4).to_csv(target / "backtest.csv", index=False)
    panel = enrich(panel)
    report = comparison(panel)
    report.round(4).to_csv(target / "comparison.csv")
    panel["quarter"] = panel.quarter.astype(str)
    panel["name"] = panel.id.map(
        {0: "Barcelona", **{i: g["name"] for i, g in GEO.items()}}
    )
    panel.round(4).to_csv(target / "metrics.csv", index=False)
    payload = {
        "geo": GEO,
        "accuracy": json.loads(
            report.rename(index=str).to_json(orient="index", double_precision=3)
        ),
        "seed": json.loads(watchlist.read_text()) if watchlist else observations(),
        "dates": panel.quarter.unique().tolist(),
        "tests": json.loads(results.to_json(orient="records", double_precision=3)),
        "rows": json.loads(
            panel.drop(columns=["name", "quarter", "id"]).to_json(
                orient="split", index=False, double_precision=4
            )
        ),
    }
    template = (BASE / "explorer.html").read_text()
    content = json.dumps(
        payload, ensure_ascii=False, allow_nan=False, separators=(",", ":")
    ).replace("</", "<\\/")
    (target / "Barcelona-housing.html").write_text(
        template.replace("WATCH_SCRIPT", (BASE / "watchlist.js").read_text()).replace(
            "ATLAS_PAYLOAD", content.replace("<", r"\u003c")
        )
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--watchlist",
        type=Path,
        help="Use a private JSON export in place of the public samples",
    )
    build(BASE / "out", parser.parse_args().watchlist)
