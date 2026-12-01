# Hybrid Application Locations — Decision Record

**App:** Active Water Right Applications (jeffmarti/wr-applications), published on Posit Connect Cloud **Decided:** November 30, 2026, by Jeff, with Claude **Implemented in:** `pipeline/hybrid_locations.R` (weekly pipeline step 3 of 4)

------------------------------------------------------------------------

## 1. The question

The app originally placed every active New and Change application at the PLSS centroid (section, quarter, or quarter-quarter) of the TRS recorded in WRTS. Ecology has also mapped the **place of use (POU)** for most applications in its Water Resources Map Service. Could the two sources be combined to place applications more precisely, and to place some that TRS geocoding can't?

## 2. The two location sources

| Source | What it represents | Strength | Weakness |
|----|----|----|----|
| **PLSS TRS centroid** (WRTS TRS, geocoded against BLM CadNSDI) | The **point of diversion / withdrawal** | Covers \~98% of applications | Precise only to the section, quarter, or quarter-quarter; every application in a section stacks on one spot |
| **Ecology POU polygon** (MapServer layer 197, joined by `WR_DOC_ID`) | The **place of use** | Parcel-level precision; covers some records the TRS can't | Not mapped for every application (fewer Change apps); a POU can be large or far from the diversion |

**Key fact (confirmed by Jeff):** the TRS in WRTS is the point of diversion/withdrawal, not the place of use. So the two sources can describe different places, and the map has to pick one meaning.

## 3. What the map represents

The map shows **where water is diverted or withdrawn**. That is the location most relevant to water management. Return flow is out of scope.

A POU point is used only when it is a **more precise stand-in for the point of diversion**, meaning the two are effectively in the same place.

## 4. The decision rule

For each application:

| Condition | Location used | `loc_reason` shown in popup |
|----|----|----|
| POU ≤ **640 acres** AND TRS point within **1 mile** of the POU polygon | Point inside the POU | Ecology-mapped place of use |
| POU \> 640 acres | TRS centroid | PLSS centroid, point of diversion/withdrawal (place of use over 640 acres) |
| TRS point \> 1 mile from the POU | TRS centroid | PLSS centroid, point of diversion/withdrawal (more than 1 mile from place of use) |
| POU mapped, but TRS could not be geocoded | Point inside the POU | Ecology-mapped place of use (TRS could not be geocoded) |
| No POU mapped | TRS centroid | PLSS centroid, point of diversion/withdrawal (place of use not mapped by Ecology) |
| Ecology's map service down and no cached POU | TRS centroid | PLSS centroid, point of diversion/withdrawal (Ecology map service unavailable at last refresh) |

The size rule is checked before the distance rule. The POU point is placed with `st_point_on_surface()`, which always lands inside the polygon. A true centroid can fall outside an irregular or multi-part POU.

## 5. Why these thresholds

**640 acres (one section).** A POU no larger than a section gives a point at least as precise as a section centroid. Above that size, a point inside the POU loses its advantage. Large POUs are mostly municipal service areas (purpose MU) and irrigation districts (IR), whose withdrawals can be many miles from where the water is used. Example: Blaine City G1-28485 has a POU of about 6,000 acres, so it is placed at its section centroid.

**1 mile.** A section centroid can be up to about 0.7 miles from any point in its section, so 1 mile allows for that plus a little slack. Beyond it, the diversion and the place of use are genuinely apart. Examples: - **Columbia River pump diversions serving inland farms.** For instance, many applications share T05N R26E S18 with POUs 10–14 miles inland. - **Trust water rights (IFlow).** The TRS is the original right's point of diversion, which can be tens of miles from the mapped POU. Example: Ste Michelle Paterson, about 101 miles.

The distance rule handles trust water automatically, so no separate rule by purpose code is needed.

## 6. Validation (evaluation run, November 30, 2026)

From the stand-alone evaluation script `hybrid_app_locations.R` on 3,416 applications with both a TRS point and a POU:

- **95.0%** have the TRS point within 1 mile of the POU polygon.
- **Median distance** from the TRS point to the POU point is **0.40 mi**. That is close to the theoretical average distance from the center of a 1-mile square to a random point inside it (about 0.38 mi). This independently confirms that the TRS geocoding behaves as a section centroid should.
- **27.2%** have the TRS point inside the POU polygon. That is expected, because the median POU is about 40 acres, a sixteenth of a section, so it is not a problem.
- **107** applications (about 3%) are more than 2 miles apart. The review list is in `trs_vs_pou_discrepancies.csv`. They fall into the patterns in section 5, plus some routine 2–4 mile mismatches.

## 7. Results (first production run, November 30, 2026)

The local run and the GitHub Actions run produced identical counts, with POU source **LIVE**:

|                                           | Count              | \%       |
|-------------------------------------------|--------------------|----------|
| Ecology POU, within limits                | 2,856              | 70.9     |
| Ecology POU, TRS not geocodable (rescued) | 72                 | 1.8      |
| TRS, POU over 640 acres                   | 439                | 10.9     |
| TRS, POU more than 1 mile away            | 121                | 3.0      |
| TRS, no POU mapped                        | 542                | 13.4     |
| **Located**                               | **4,030 of 4,045** | **99.6** |

Not located: 15 (13 with no BLM section match, 2 whose TRS couldn't be read), down from 86 with TRS alone. Coverage rose from about 98% with TRS alone to 99.6%.

## 8. Resilience when Ecology's server is down

`hybrid_locations.R` never stops the pipeline.

1.  Each successful run saves the POU points to `pipeline/cache/pou_points_cache.csv`, which GitHub Actions commits every week.
2.  If layer 197 can't be reached, or returns fewer than **half** as many POUs as the cache, the cached POU points are used.
3.  With no cache either, every application uses its TRS point.

The status (`live`, `cache` or `none`) is passed to the app. When it isn't `live`, the sidebar shows an amber note. The cache changes in git every week because each entry carries its download date. That is expected.

## 9. Files

| File | Role |
|----|----|
| `pipeline/hybrid_locations.R` | Production step: downloads layer 197, applies the rule, manages the cache. Thresholds are in SETTINGS. |
| `pipeline/prepare_app_data.R` | Reads the step's output; passes `loc_source`, `loc_reason`, counts and POU status to the app. |
| `app.R` | Location basis row in popups, KMZ files and CSV download; sidebar counts; About → Locations and Not Mapped text. |
| `pipeline/cache/pou_points_cache.csv` | Last good POU points (the fallback). |
| `hybrid_app_locations.R` (project root) | Stand-alone evaluation script with QGIS outputs (`output/hybrid_app_points.gpkg`: hybrid points, TRS points, POU polygons; discrepancy CSV). Rerun it whenever the thresholds are reconsidered. |

## 10. Changing the rule later

Edit `MAX_POU_ACRES` and `MAX_TRS_DIST_MI` in the SETTINGS of `pipeline/hybrid_locations.R`. The app's About text and popup wording pick up the new values automatically. To check the effect first, set the same values in `hybrid_app_locations.R`, run it, and review the decision table and the GeoPackage in QGIS.

## 11. Open items

- Spot-check the largest outliers in WRTS (the top of `trs_vs_pou_discrepancies.csv`), especially trust water Change applications such as CS4-00756CTCL and CS4-00788CTCLsb24.
- **Why does layer 197 have more active applications than layers 22 and 25?** Question sent to Ecology staff on November 30, 2026. They are finding the right person to look into it. Awaiting a reply.
