"""python build.py writes a portable HTML explorer and two CSV exports."""

import json

import pandas as pd

from model import BASE, GEO, analyse, backtest, load


def build(target):
    panel = analyse(load())
    results = pd.concat(
        [backtest(panel, lag).assign(delay=lag - 4) for lag in (5, 6, 8)]
    )
    target.mkdir(exist_ok=True, parents=True)
    results.round(4).to_csv(target / "backtest.csv", index=False)
    panel["quarter"] = panel.quarter.astype(str)
    panel["name"] = panel.id.map(
        {0: "Barcelona", **{i: g["name"] for i, g in GEO.items()}}
    )
    panel.round(4).to_csv(target / "metrics.csv", index=False)
    payload = {
        "geo": GEO,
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
        template.replace("ATLAS_PAYLOAD", content)
    )


if __name__ == "__main__":
    build(BASE / "out")
