# ==============================================================================
# FASE 1B (VÍA PRINCIPAL - MÁXIMA CALIDAD): EXTRACCIÓN SATELITAL VÍA GEE
# Salida: data/interim/satelital_343.csv
# ==============================================================================
import os
import json
import time
import ee
import geopandas as gpd
import pandas as pd

os.makedirs("data/interim", exist_ok=True)
os.makedirs("outputs/logs", exist_ok=True)

PROJECT_ID = os.environ.get("GEE_PROJECT", "").strip()
if not PROJECT_ID:
    raise RuntimeError("Define la variable de entorno GEE_PROJECT con tu ID de proyecto de Google Earth Engine.")

ee.Initialize(project=PROJECT_ID)

# 1. Cargar 343 municipios y simplificar ligeramente geometría (tolerancia ~55m) para envío ligero a GEE
gdf = gpd.read_file("data/raw/geo/municipios_bolivia_2024.geojson").to_crs("EPSG:4326")
gdf["cod_mun"] = (
    gdf["idep"].astype(str).str.zfill(2)
    + gdf["iprov"].astype(str).str.zfill(2)
    + gdf["imun"].astype(str).str.zfill(2)
)
gdf["geometry"] = gdf["geometry"].simplify(tolerance=0.0005, preserve_topology=True).buffer(0)

# 2. Definir imágenes satelitales 2024 (y control 2012) en GEE
# 2A. VIIRS Annual V2.2 (2024 y 2012)
viirs_2024 = (
    ee.ImageCollection("NOAA/VIIRS/DNB/ANNUAL_V22")
    .filterDate("2024-01-01", "2025-01-01")
    .first()
    .select(
        ["average_masked", "median_masked", "maximum", "cf_cvg"],
        ["viirs_avg_2024", "viirs_med_2024", "viirs_max_2024", "viirs_cf_cvg_2024"],
    )
)
viirs_2012 = (
    ee.ImageCollection("NOAA/VIIRS/DNB/ANNUAL_V22")
    .filterDate("2012-01-01", "2013-01-01")
    .first()
    .select(["average_masked"], ["viirs_avg_2012"])
)

# 2B. Sentinel-2 SR Harmonized 2024 (máscara de nubes/sombras por SCL, excluye 0,1,3,8,9,10)
def mask_s2_and_indices(img):
    scl = img.select("SCL")
    mask = (
        scl.neq(0).And(scl.neq(1)).And(scl.neq(3))
        .And(scl.neq(8)).And(scl.neq(9)).And(scl.neq(10))
    )
    scaled = img.updateMask(mask).divide(10000.0)
    ndvi = scaled.normalizedDifference(["B8", "B4"]).rename("ndvi_2024")
    mndwi = scaled.normalizedDifference(["B3", "B11"]).rename("mndwi_2024")
    return img.addBands([ndvi, mndwi]).select(["ndvi_2024", "mndwi_2024"])

s2_2024 = (
    ee.ImageCollection("COPERNICUS/S2_SR_HARMONIZED")
    .filterDate("2024-01-01", "2025-01-01")
    .filter(ee.Filter.lt("CLOUDY_PIXEL_PERCENTAGE", 40))
    .map(mask_s2_and_indices)
    .median()
)

# 2C. Área urbana ocupada (m2) — Doble medición: Dynamic World 2024 (clase 6 = Built) vs MODIS MCD12Q1 (clase 13)
dw_built_m2 = (
    ee.ImageCollection("GOOGLE/DYNAMICWORLD/V1")
    .filterDate("2024-01-01", "2025-01-01")
    .select("label")
    .mode()
    .eq(6)
    .multiply(ee.Image.pixelArea())
    .rename("m2_auo_dw")
)

modis_latest = (
    ee.ImageCollection("MODIS/061/MCD12Q1")
    .sort("system:time_start", False)
    .first()
)
modis_year = ee.Date(modis_latest.get("system:time_start")).get("year").getInfo()
print(f"Año más reciente MODIS MCD12Q1 en GEE: {modis_year}")

modis_built_m2 = (
    modis_latest.select("LC_Type1")
    .eq(13)
    .multiply(ee.Image.pixelArea())
    .rename("m2_auo_modis")
)

# Apilar capas continuas (media zonal) y capas de área (suma zonal)
img_viirs = viirs_2024.addBands(viirs_2012)
img_s2 = s2_2024

# 3. Extracción por lotes con checkpoint (20 municipios por lote)
out_csv = "data/interim/satelital_343.csv"
done_codes = set()
rows = []
if os.path.exists(out_csv):
    prev = pd.read_csv(out_csv, dtype={"cod_mun": str})
    rows = prev.to_dict("records")
    done_codes = set(prev["cod_mun"])
    print(f"Reanudando checkpoint: {len(done_codes)} municipios ya procesados.")

pendientes = gdf[~gdf["cod_mun"].isin(done_codes)].reset_index(drop=True)
BATCH = 20

for start in range(0, len(pendientes), BATCH):
    sub = pendientes.iloc[start : start + BATCH]
    feats = []
    for _, r in sub.iterrows():
        geom_json = json.loads(gpd.GeoSeries([r.geometry]).to_json())["features"][0]["geometry"]
        feats.append(ee.Feature(ee.Geometry(geom_json), {"cod_mun": r["cod_mun"]}))
    fc = ee.FeatureCollection(feats)

    t0 = time.time()
    # a) VIIRS (media y suma total de radiancia por municipio a 464m)
    res_v_mean = img_viirs.reduceRegions(fc, ee.Reducer.mean(), scale=464, tileScale=4).getInfo()["features"]
    res_v_sum = viirs_2024.select(["viirs_avg_2024"]).reduceRegions(fc, ee.Reducer.sum(), scale=464, tileScale=4).getInfo()["features"]
    # b) Sentinel-2 NDVI y MNDWI (escala 100m para agregación municipal ágil)
    res_s2 = img_s2.reduceRegions(fc, ee.Reducer.mean(), scale=100, tileScale=4).getInfo()["features"]
    # c) Área urbana Dynamic World (escala 30m) y MODIS (escala 500m)
    res_dw = dw_built_m2.reduceRegions(fc, ee.Reducer.sum(), scale=30, tileScale=4).getInfo()["features"]
    res_md = modis_built_m2.reduceRegions(fc, ee.Reducer.sum(), scale=500, tileScale=4).getInfo()["features"]

    # Indexar por cod_mun
    d_vmean = {f["properties"]["cod_mun"]: f["properties"] for f in res_v_mean}
    d_vsum = {f["properties"]["cod_mun"]: f["properties"].get("sum") for f in res_v_sum}
    d_s2 = {f["properties"]["cod_mun"]: f["properties"] for f in res_s2}
    d_dw = {f["properties"]["cod_mun"]: f["properties"].get("sum") for f in res_dw}
    d_md = {f["properties"]["cod_mun"]: f["properties"].get("sum") for f in res_md}

    for cm in sub["cod_mun"]:
        vm = d_vmean.get(cm, {})
        s2p = d_s2.get(cm, {})
        rows.append({
            "cod_mun": cm,
            "fuente_satelital": "GEE_VIIRS_S2_DW_MODIS",
            "viirs_avg_2024": vm.get("viirs_avg_2024"),
            "viirs_med_2024": vm.get("viirs_med_2024"),
            "viirs_max_2024": vm.get("viirs_max_2024"),
            "viirs_sum_2024": d_vsum.get(cm),
            "viirs_cf_cvg_2024": vm.get("viirs_cf_cvg_2024"),
            "viirs_avg_2012": vm.get("viirs_avg_2012"),
            "ndvi_2024": s2p.get("ndvi_2024"),
            "mndwi_2024": s2p.get("mndwi_2024"),
            "m2_auo_dw": d_dw.get(cm),
            "m2_auo_modis": d_md.get(cm),
            "modis_year": modis_year,
        })

    pd.DataFrame(rows).sort_values("cod_mun").to_csv(out_csv, index=False)
    print(f"Lote {start+1}-{min(start+BATCH, len(pendientes))} OK ({time.time()-t0:.1f}s) | Acumulado: {len(rows)}/343")

print("Extracción satelital GEE completada:", out_csv)