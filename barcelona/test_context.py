import tempfile
import unittest
from pathlib import Path

import pandas as pd

from build import build
from context import comparison, context_gaps, enrich
from model import DATA, analyse, load


class ContextTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.panel = enrich(analyse(load()))

    def test_population_and_district(self):
        pop = pd.read_csv(DATA / "population.csv", index_col="id")
        self.assertTrue((pop.loc[0] == pop.drop(index=0).sum()).all())
        q = self.panel[self.panel.quarter == "2026Q2"].set_index("id")
        self.assertAlmostEqual(q.loc[68, "completions"], 4.45324, 4)
        self.assertEqual(q.loc[68, "completions"], q.loc[69, "completions"])
        self.assertAlmostEqual(q.loc[68, "populationChange"], 0.50053, 4)

    def test_vintages(self):
        p = self.panel[self.panel.id == 68].set_index("quarter")
        self.assertEqual(p.loc["2026Q1", "incomeYear"], 2023)
        self.assertEqual(p.loc["2026Q2", "income"], 21440)
        self.assertEqual(p.loc["2026Q2", "sample"], 1301)
        self.assertTrue(p.loc[:"2023Q4", "builtYear"].isna().all())
        self.assertTrue(pd.isna(p.loc["2026Q3", "contextGap"]))
        self.assertTrue(
            self.panel.loc[self.panel["sample"] < 30, "contextGap"].isna().all()
        )

    def test_exclusion(self):
        p = (
            self.panel[self.panel.quarter == "2026Q2"]
            .set_index("id", drop=False)
            .copy()
        )

        def estimate():
            return p.loc[68, "price"] / (1 + context_gaps(p).loc[68] / 100)

        before = estimate()
        p.loc[68, "price"] *= 1.5
        self.assertAlmostEqual(before, estimate())
        p.loc[68, "income"] = None
        self.assertNotIn(68, context_gaps(p).index)

    def test_common_coverage(self):
        checks = comparison(self.panel)
        self.assertEqual(len(checks), 10)
        self.assertEqual(checks.loc["2026Q2", "areas"], 63)
        self.assertAlmostEqual(checks.loc["2026Q2", "context_mape"], 6.084, 3)
        self.assertAlmostEqual(checks.loc["2026Q2", "baseline_mape"], 7.796, 3)

    def test_escaped_private_override_and_public_default(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            seed = root / "seed.json"
            seed.write_text('["</script><script>privateMarker"]')
            page = root / "Barcelona-housing.html"
            build(root, seed)
            self.assertNotIn("<script>privateMarker", page.read_text())
            self.assertNotIn("kyero.com/en/property/21408626", page.read_text())
            self.assertNotIn("WATCH_SCRIPT", page.read_text())
            build(root)
            self.assertNotIn("privateMarker", page.read_text())
            self.assertIn("kyero.com/en/property/21408626", page.read_text())
