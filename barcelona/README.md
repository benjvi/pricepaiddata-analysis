# Barcelona housing atlas

Explore second-hand housing in all 73 Barcelona neighbourhoods. The original Haskell repeat-sales experiment remains independent in the parent directory. This implementation uses published data and runs locally, including offline once dependencies are installed. See [Evidence and next sources](SOURCES.md) for existing valuation models and the proposed listing pipeline.

## Run

From the repository root with Python 3.12, run

```sh
cd barcelona
python -m venv .venv
. .venv/bin/activate
python -m pip install -r requirements.txt
python -m unittest -v
python build.py
```

Open `out/Barcelona-housing.html` in a browser. All chart data and boundaries are embedded. The build also writes `out/metrics.csv` with every area and period and `out/backtest.csv` with the selected IDs and outcomes for each rule. ID 0 is the separately published city total.

## Explore

1. **Sales.** Select a neighbourhood, map layer and quarter. The initial view shows el Poblenou. Compare the latest quarter with the trailing year. The indexed chart compares a barri and the city with INE's Catalonia second-hand IPV, rebased to the first shared year. Only IPV adjusts for housing quality. Real prices use national CPI in 2025 euros.
2. **Liquidity.** Check changes in activity alongside prices and turnover. Sales per thousand residential cadastral entries are a proxy for turnover. Falling turnover with firm prices is worth investigating. The data cannot distinguish fewer willing sellers from fewer buyers. Asking spreads compare different pools of homes. An individual buyer's negotiation discount requires linked evidence.
3. **Value.** Choose 2026 Q2 for the latest common rent and sales window. Sort by peer gap or neighbour gap. Check sales volume, average size, yield, turnover and historical stability. Search and filter by district or minimum sales, then export the visible rows. Map colours are within-period quintiles. Use the actual numbers to compare over time.

For example, over the year ending 2026 Q2, Diagonal Mar averaged about €6,452/m². It was 12% below the peer estimate yet 25% above the median of adjacent areas. Different waterfront exposure, unit types and rental markets can all matter. Such a disagreement calls for inspection of comparable flats before treating an area as cheap.

## Definitions

- Quarterly prices are means per built square metre. Four-quarter prices and sizes weight each observed quarter by the number of sales. Suppressed positive-volume quarters invalidate the window. Zero-sale quarters have zero weight. Published annual statistics can differ because of rounding, revisions, suppression and differing denominators.
- Year-on-year change compares successive non-overlapping trailing years. Real prices deflate each quarter before averaging. A missing rate stays missing. City totals include transactions that could not be geolocated to a barri.
- Yield is 12 times the unweighted mean of four quarterly new contract rents per m² divided by trailing sale price per m². This describes different samples and omits vacancy, tax, financing, operating costs and regulatory constraints.
- Asking and sold prices are paired by completed calendar year. The 2025 comparison remains labelled 2025 during 2026. Data for grouped neighbourhoods are excluded. The displayed year is an observation date. Publication dates can be later.
- Peer gap is 100 × (observed / predicted − 1). Estimate log price from log rent, log mean sold area and district indicators across barris with at least 30 sales. Apply an L2 penalty of 4 to district coefficients only. Use the diagonal of the regression projection matrix to calculate exact leave-one-out predictions. A minimum of 30 eligible areas is required. The penalty and thresholds are modelling choices. Amenities, property condition, building mix and policy changes can drive persistent residuals.
- Neighbour gap uses the median price among adjoining barris with at least 30 annual sales. Require two or more eligible neighbours. Adjacency approximates shared edges using two or more common boundary points to six decimals in the original coordinates. The map uses simplified polygons only for display.

## Historical test

Every Q4, rank the same eligible universe on each of six measures. Require complete signals and at least 30 sales. Select the top fifth, rounded down, breaking ties by official ID. Compare against both an equal-weight basket of all eligible areas and the official city mean.

Allow two reporting quarters by default, then start a full four-quarter entry window. For a 2019 Q4 signal, entry is 2020 Q3 through 2021 Q2. A three-year exit is 2023 Q3 through 2024 Q2. No entry quarter overlaps the signal. Delay controls offer one, two or four quarters. Only outcomes observed by the end of the dataset are used. Missing individual returns are omitted after selection, with counts shown. This can bias results. CSV gains are before costs. In the UI, purchase and sale costs are editable fractions of their respective prices, starting at zero.

Default mean cumulative price changes in this snapshot

| Screen | 3 years | 5 years |
|---|---:|---:|
| Barcelona | 9.2% | 14.8% |
| All eligible | 11.0% | 15.6% |
| Highest gross rent yield | 16.6% | 22.1% |
| Lowest price per m² | 14.8% | 20.5% |
| Below peers | 14.3% | 19.5% |
| Below neighbours | 12.8% | 19.2% |
| Volume growth | 11.5% | 17.4% |
| Price momentum | 9.3% | 14.3% |

The seven three-year cohorts and five five-year cohorts overlap. The same neighbourhoods recur and most of the history covers a rising market. Changing property mix, missing outcomes, revised source files and assumed publication delays limit inference. Signals exclude annual asks and cadastral stock because release history is incomplete. The backtest measures area averages, without matching dwellings. Neither these results nor the regression establish a forecast or a property valuation.

## Refresh

The checked-in snapshot avoids live calls at build time. Run `python refresh.py` to recreate the quarterly panel, geometry and source checksums. The downloader reuses files in `.cache/`. Move aside the cached files for changed sources before refreshing. Review the diff against the previous snapshot, especially when publishers revise workbooks. The two annual municipal extracts are maintained separately as described in [SOURCES.md](SOURCES.md).

For another quarter, advance `END` in `refresh.py`, check the workbook layouts, update coverage labels and controls in `explorer.html`, and update snapshot-specific tests and documentation. Run the tests and rebuild. Keep raw or licensed listing records outside this public repository.
