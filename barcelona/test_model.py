import tempfile
import unittest
from pathlib import Path

import numpy as np
import pandas as pd

from build import build
from model import GEO, analyse, backtest, load, peer_gaps, selection


class AtlasTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.raw = load()
        cls.panel = analyse(cls.raw)

    def test_calendar_and_identifiers(self):
        self.assertEqual(len(self.raw), 52 * 74)
        self.assertEqual(self.raw.quarter.nunique(), 52)
        self.assertTrue((self.raw.groupby("quarter").id.nunique() == 74).all())
        self.assertEqual(set(GEO), set(range(1, 74)))
        self.assertEqual(GEO[68]["name"], "el Poblenou")
        for area, g in GEO.items():
            for adjacent in g["adj"]:
                self.assertIn(area, GEO[adjacent]["adj"])

    def test_official_counts_and_lagged_sources(self):
        p = self.panel.set_index(["quarter", "id"])
        self.assertEqual(p.loc[(pd.Period("2025Q4"), 0), "volume"], 14515)
        self.assertEqual(p.loc[(pd.Period("2025Q4"), 68), "volume"], 285)
        q = p.loc[(pd.Period("2026Q3"), 68)]
        self.assertEqual(q.quarterSales, 75)
        self.assertAlmostEqual(q.quarterPrice, 6149.78)
        self.assertAlmostEqual(q.turnover, 310000 / 14476)
        self.assertEqual(q.ask, 6035)
        self.assertAlmostEqual(q.spread, p.loc[(pd.Period("2025Q4"), 68), "spread"])
        self.assertTrue(q[["gross", "rent", "gap"]].isna().all())
        self.assertTrue(pd.isna(p.loc[(pd.Period("2025Q4"), 39), "ask"]))
        self.assertTrue(pd.isna(p.loc[(pd.Period("2017Q4"), 68), "turnover"]))

    def test_real_prices_and_suppression(self):
        raw = self.raw[self.raw.id == 68].tail(4)
        expected = np.average(raw.price * 100 / raw.cpi, weights=raw.sales)
        row = self.panel[self.panel.id == 68].iloc[-1]
        self.assertAlmostEqual(row.real, expected)
        self.assertAlmostEqual(row.price, np.average(raw.price, weights=raw.sales))
        missing = self.panel[
            (self.panel.quarterSales > 0) & self.panel.quarterPrice.isna()
        ]
        self.assertGreater(len(missing), 0)
        self.assertTrue(missing.price.isna().all())
        self.assertTrue(self.raw.price.dropna().gt(0).all())

    def test_peer_prediction_excludes_target(self):
        group = self.panel[self.panel.quarter == "2026Q2"].copy()
        i = group.index[group.id == 68][0]
        before = group.loc[i, "price"] / (1 + peer_gaps(group).loc[i] / 100)
        group.loc[i, "price"] *= 1.5
        after = group.loc[i, "price"] / (1 + peer_gaps(group).loc[i] / 100)
        self.assertAlmostEqual(before, after, places=6)

    def test_selection_does_not_use_future_prices(self):
        q = pd.Period("2019Q4")
        earlier = analyse(self.raw[self.raw.quarter <= q])
        pd.testing.assert_frame_equal(earlier, self.panel[self.panel.quarter <= q])
        picked = selection(earlier[earlier.quarter == q])
        self.assertEqual(len(picked), 8)
        self.assertNotIn(0, picked["Below peers"])
        self.assertEqual(len(picked["Lowest price"]), len(picked["All eligible"]) // 5)

    def test_forward_windows_and_missing_outcomes(self):
        with self.assertRaises(ValueError):
            backtest(self.panel, 4)
        results = backtest(self.panel)
        self.assertEqual(len(results), (7 + 5) * 8)
        self.assertTrue((results.observed <= results.selected).all())
        self.assertTrue((results.observed < results.selected).any())
        for r in results.itertuples():
            self.assertEqual(pd.Period(r.entry) - 6, pd.Period(r.signal))
            self.assertEqual(pd.Period(r.entry) + 4 * r.years, pd.Period(r.exit))
        first = results.iloc[0]
        city = self.panel[self.panel.id == 0].set_index("quarter").price
        self.assertAlmostEqual(
            first.gain, 100 * (city[first.exit] / city[first.entry] - 1)
        )

    def test_portable_output(self):
        with tempfile.TemporaryDirectory() as tmp:
            build(Path(tmp))
            page = (Path(tmp) / "Barcelona-housing.html").read_text()
            self.assertNotIn("ATLAS_PAYLOAD", page)
            self.assertNotIn("<script src=", page)
            self.assertIn("el Poblenou", page)
            self.assertEqual(len(pd.read_csv(Path(tmp) / "metrics.csv")), len(self.raw))


if __name__ == "__main__":
    unittest.main()
