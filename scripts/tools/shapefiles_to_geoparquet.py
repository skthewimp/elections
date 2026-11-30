"""Convert every shapefile under geo/ and legacy/spatial/ to GeoParquet.

Each <name>.shp gets a <name>.parquet next to it. The shapefiles are left in
place: the R notebooks read them with sf, and the GDAL in this R build has no
Parquet driver.

Each conversion is checked before it counts: same row count, same CRS, same
geometry types (no silent Polygon -> MultiPolygon promotion) and identical
geometries after a round trip.

Run:
    /Users/Karthik/envs/datascience/.venv/bin/python scripts/tools/shapefiles_to_geoparquet.py
"""

from pathlib import Path

import geopandas as gpd

REPO_ROOT = Path("/Users/Karthik/Documents/work/elections")
SEARCH_DIRS = [REPO_ROOT / "geo", REPO_ROOT / "legacy" / "spatial"]

shapefiles = sorted(p for d in SEARCH_DIRS for p in d.rglob("*.shp"))
print(f"{len(shapefiles)} shapefiles found")

shapefile_bytes = 0
parquet_bytes = 0
failures = []

for shp in shapefiles:
    out = shp.with_suffix(".parquet")

    try:
        original = gpd.read_file(shp)
        original.to_parquet(out)
        round_trip = gpd.read_parquet(out)

        # Validation: the parquet must hold exactly what the shapefile held.
        assert len(round_trip) == len(original), "row count differs"
        assert round_trip.crs == original.crs, "CRS differs"
        assert (round_trip.geom_type.fillna("") == original.geom_type.fillna("")).all(), "geometry types differ"
        assert round_trip.geometry.geom_equals_exact(original.geometry, tolerance=0).fillna(
            original.geometry.isna()
        ).all(), "geometries differ"
    except Exception as error:  # report and carry on with the other files
        failures.append((shp, repr(error)))
        out.unlink(missing_ok=True)
        continue

    # A shapefile is several files (.shp .shx .dbf .prj .cpg ...).
    siblings = [p for p in shp.parent.glob(shp.stem + ".*") if p.suffix.lower() != ".parquet"]
    shapefile_bytes += sum(p.stat().st_size for p in siblings)
    parquet_bytes += out.stat().st_size

print(f"converted {len(shapefiles) - len(failures)} of {len(shapefiles)}")
print(f"shapefile size {shapefile_bytes / 1e6:,.0f} MB -> GeoParquet {parquet_bytes / 1e6:,.0f} MB")
for shp, error in failures:
    print(f"FAILED {shp.relative_to(REPO_ROOT)}: {error}")
