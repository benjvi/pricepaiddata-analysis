"""Rebuild the quarterly source snapshot and neighbourhood geometry from public files."""

import hashlib
import json
import re
from pathlib import Path
from urllib.request import urlopen

import pandas as pd

BASE = Path(__file__).resolve().parent
DATA = BASE / "data"
CACHE = BASE / ".cache"
G = (
    "https://habitatge.gencat.cat/web/.content/home/dades/estadistiques/"
    "01_Estadistiques_de_construccio_i_mercat_immobiliari/"
)
SALES = (
    G
    + "02_Compravenda_i_preu_de_venda/02_Compravendes_d_habitatges_registrades_i_el_preu_de_venda/"
)
RENT = G + "03_Mercat_de_lloguer/03_Lloguers_Barcelona_per_districtes_i_barris/"
INE = "https://servicios.ine.es/wstempus/js/ES/DATOS_SERIE/"
END = "2026Q3"
manifest = {}


def source(name, url):
    path = CACHE / name
    if not path.exists():
        with urlopen(url, timeout=60) as response:
            payload = response.read()
        if not payload.startswith((b"PK", b"\xd0\xcf", b"{")):
            raise ValueError(f"Unexpected download for {url}")
        path.write_bytes(payload)
    manifest[name] = {
        "url": url,
        "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
    }
    return path


def rows(df):
    # Districts use the same numeric keys as barris. Locate the second block explicitly.
    markers = df[1].astype(str).str.strip()
    start = df.index[markers.str.startswith("Barris")][-1] + 1
    frame = df.iloc[start : start + 73].copy()
    if (
        frame[0].astype(int).tolist() != list(range(1, 74))
        or "Poblenou" not in frame.iloc[67, 1]
    ):
        raise ValueError("Unexpected neighbourhood sequence")
    city = df.loc[markers.str.fullmatch(r"Barcelona\*?")].copy()
    if len(city) != 1:
        raise ValueError("Missing or repeated Barcelona total")
    result = pd.concat([city, frame], ignore_index=True)
    return result


def quarterly_sales():
    for y in range(2013, int(END[:4]) + 1):
        ext = "xls" if y <= 2017 or y == 2020 else "xlsx"
        name = f"BCN_usat_trimestral_{y}" if y < 2025 else f"Trimestrals_Barcelona_{y}"
        book = pd.ExcelFile(source(f"sales{y}.{ext}", f"{SALES}{y}/{name}.{ext}"))
        for sheet in book.sheet_names:
            if not re.fullmatch(rf"[1-4]t{y % 100}", sheet):
                continue  # Exclude YTD and rolling-year sheets
            df = book.parse(sheet, header=None)
            cols = [2, 3, 5] if y < 2025 else [4, 9, 17]
            if y >= 2025 and any(
                "usat" not in str(df[c].iloc[:10].tolist()).lower() for c in cols
            ):
                raise ValueError(f"Check second-hand columns for {sheet}")
            part = rows(df)[cols].apply(pd.to_numeric, errors="coerce")
            part.columns = ["sales", "size", "price"]
            part["quarter"] = f"{y}Q{sheet[0]}"
            yield part.rename_axis("id").reset_index()


def rents():
    book = pd.ExcelFile(
        source(
            "trimestral_bcn_lloguer_m2.xlsx", RENT + "trimestral_bcn_lloguer_m2.xlsx"
        )
    )
    for year in book.sheet_names:
        if not year.isdigit() or int(year) < 2014:
            continue
        frame = rows(book.parse(year, header=None))
        for q in range(1, 5):
            yield pd.DataFrame(
                {
                    "quarter": f"{year}Q{q}",
                    "id": frame.index,
                    "rent": pd.to_numeric(frame[q + 1], errors="coerce"),
                }
            )


def indices():
    for key, code in [("cpi", "IPC290751"), ("ipv", "IPV1387")]:
        url = f"{INE}{code}?date=20130101:{END[:4]}1231"
        raw = json.loads(source("inecpi" if key == "cpi" else "ipv", url).read_bytes())
        df = pd.DataFrame(raw["Data"])
        if raw["COD"] != code or df.duplicated(["Anyo", "FK_Periodo"]).any():
            raise ValueError(code)
        quarter = (df.FK_Periodo + 2) // 3 if key == "cpi" else df.FK_Periodo - 18
        grouped = df.Valor.groupby(df.Anyo.astype(str) + "Q" + quarter.astype(str))
        yield (
            grouped.mean()
            .where(grouped.count() == (3 if key == "cpi" else 1))
            .rename(key)
        )


def main():
    CACHE.mkdir(exist_ok=True)
    panel = pd.concat(quarterly_sales()).sort_values(["quarter", "id"])
    panel = panel.loc[panel.quarter <= END]
    expected = pd.MultiIndex.from_product(
        [pd.period_range("2013Q4", END, freq="Q").astype(str), range(74)]
    )
    if not panel.set_index(["quarter", "id"]).index.equals(expected):
        raise ValueError("Missing or duplicate quarters")
    panel = panel.merge(
        pd.concat(rents()), on=["quarter", "id"], how="left", validate="1:1"
    )
    for idx in indices():
        panel = panel.join(idx, on="quarter", validate="m:1")
    # Blank Q3 for Can Peguera. Annual total 1 equals Q1, with Q2 and Q4 zero.
    blank = (panel.id == 47) & (panel.quarter == "2025Q3") & panel.sales.isna()
    panel.loc[blank, "sales"] = 0
    for c in ["price", "size", "rent"]:
        panel[c] = panel[c].where(
            panel[c] > 0
        )  # Suppressed values often encoded as zero
    if panel[["sales", "cpi", "ipv"]].isna().any().any() or (panel.sales < 0).any():
        raise ValueError("Check counts or index coverage")
    panel["sales"] = panel.sales.astype(int)
    geo = source(
        "map.json",
        "https://raw.githubusercontent.com/martgnz/bcn-geodata/master/barris/barris.geojson",
    )
    from geography import simplify

    shapes = simplify(json.loads(geo.read_bytes()))
    (DATA / "barris.json").write_text(
        json.dumps(shapes, ensure_ascii=False, separators=(",", ":")) + "\n"
    )
    panel.round(4).to_csv(DATA / "market.csv", index=False)
    (DATA / "sources.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n"
    )


if __name__ == "__main__":
    main()
