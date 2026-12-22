"""Read the public listing snapshots as observations for the offline watchlist."""

import csv
from datetime import date
from urllib.parse import urlsplit

from model import DATA, GEO


def rows(path):
    with path.open(encoding="utf-8", newline="") as stream:
        yield from csv.DictReader(stream)


def observations(root=DATA / "listings"):
    listings = {}
    urls = set()
    for row in rows(root / "properties.csv"):
        key = row["listing_id"]
        url = row["url"].rstrip("/")
        parts = urlsplit(url)
        if (
            not key
            or key in listings
            or url in urls
            or parts.scheme not in {"https", "http"}
            or not parts.hostname
            or parts.username
            or not parts.path
            or parts.query
            or parts.fragment
        ):
            raise ValueError(f"Invalid or duplicate listing {key}")
        area = float(row["area_m2"]) if row["area_m2"] else None
        barri = int(row["barri_id"])
        basis = row["area_basis"]
        if (
            barri not in GEO
            or basis not in {"built", "usable", "unknown"}
            or (area is not None and not 0 < area < float("inf"))
        ):
            raise ValueError(f"Invalid attributes for {key}")
        urls.add(url)
        listings[key] = {"url": url, "id": barri, "area": area, "basis": basis}

    result = []
    for path in sorted((root / "observations").glob("*.csv")):
        day = date.fromisoformat(path.stem).isoformat()
        if path.stem != day:
            raise ValueError(f"Expected YYYY-MM-DD.csv for {path}")
        seen = set()
        for row in rows(path):
            key = row["listing_id"]
            if key not in listings or key in seen:
                raise ValueError(f"Unknown or duplicate listing {key} on {day}")
            seen.add(key)
            status = row["status"]
            price = int(row["asking_eur"]) if row["asking_eur"] else None
            if status in {"seen", "indexed"}:
                if not price or price < 0:
                    raise ValueError(f"Missing or invalid ask for {key} on {day}")
            elif status not in {"missing", "withdrawn", "sold"} or price is not None:
                raise ValueError(f"Invalid status or unexpected ask for {key} on {day}")
            result.append(dict(listings[key], date=day, status=status, price=price))
    return result
