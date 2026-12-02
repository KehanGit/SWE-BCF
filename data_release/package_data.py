"""Stage the Zenodo dataset for Yang et al. (2025, RSE): 500 m SWE maps for the Upper Tuolumne (ASO, LRM, six
bias-correction methods) for each LOOCV date, predictor layers, and result tables. Values are copied unchanged
except that every map is clipped to the basin template (1 inside, NA outside) and written as float32 GeoTIFF
(DEFLATE), SWE in metres, NaN = no data. Each written map is checked against its source.
Usage: python package_data.py OUT_DIR"""
import glob
import os
import shutil
import sys

import numpy as np
import pandas as pd
import rasterio

P = "/Volumes/new_8t/GoogleDrive/GitHub/R/p4_swe_post_processing/data"
ASO = "/Volumes/PHD_8T_1/GoogleDrive/Research/P4_biascorrection/data/test/input/ASOUTM500"
BC = f"{P}/output/model_test/20210529_dissertation"
H = os.path.join(os.path.dirname(__file__), "..", "_original")
M = {"LS": "LinearScale", "GPR": "gaussprLinear", "BRNN": "brnn", "SVM": "svmRadialSigma", "RF": "rf", "GBM": "gbm"}
out = sys.argv[1]
os.makedirs(out, exist_ok=True)

with rasterio.open(f"{P}/input/template/TU500.tif") as t:
    tem = t.read(1).astype("float32")
    prof = t.profile
inside = tem == 1
prof.update(dtype="float32", nodata=np.nan, compress="deflate", predictor=3, count=1)


def write(src, dst):
    with rasterio.open(src) as r:
        a = r.read(1).astype("float32")
        assert r.shape == tem.shape and r.transform.almost_equals(prof["transform"]), src
        if r.nodata is not None:
            a[a == r.nodata] = np.nan
    a[~inside] = np.nan
    os.makedirs(os.path.dirname(dst), exist_ok=True)
    with rasterio.open(dst, "w", **prof) as w:
        w.write(a, 1)
    with rasterio.open(dst) as w:  # verify
        b = w.read(1)
    assert np.array_equal(np.isnan(a), np.isnan(b)) and np.allclose(a[~np.isnan(a)], b[~np.isnan(b)], rtol=0, atol=0)
    return np.nanmean(a)


best = pd.read_csv(f"{H}/run_20210529/besthistday.csv")
rows = []
for d in ["20130403"] + [str(x) for x in best.TargetDate]:
    rec = {"date": f"{d[:4]}-{d[4:6]}-{d[6:]}"}
    rec["ASO"] = write(glob.glob(f"{ASO}/ASO*{d}*.tif")[0], f"{out}/maps/{d}/ASO_SWE_500m_{d}.tif")
    rec["LRM"] = write(f"{P}/output/temp/TU_resample_{d}.tif", f"{out}/maps/{d}/LRM_SWE_500m_{d}.tif")
    if d != "20130403":
        h = str(best.set_index("TargetDate").HisASODate[int(d)])
        rec["analogue_date"] = f"{h[:4]}-{h[4:6]}-{h[6:]}"
        for k, m in M.items():
            rec[k] = write(f"{BC}/{d}_{h}_{m}_ThreeLandCovers_TU.tif", f"{out}/maps/{d}/BC_{k}_SWE_500m_{d}.tif")
    rows.append(rec)
    print(d, flush=True)
idx = pd.DataFrame(rows)
idx.rename(columns={c: f"mean_{c}_m" for c in ["ASO", "LRM", *M]}).to_csv(f"{out}/maps_index.csv", index=False)

# predictor layers (500 m, basin), land cover, template
os.makedirs(f"{out}/predictors", exist_ok=True)
for f in sorted(glob.glob(f"{P}/input/template/TU_vars/UTM500/*.tif")):
    shutil.copy2(f, f"{out}/predictors/")
shutil.copy2(f"{P}/input/template/TU500.tif", f"{out}/predictors/basin_template_500m.tif")
# land cover (1 other, 2 alpine, 3 forest) on the basin grid: the layer the models were built with
# (Landcover_SNM_500m_t3.tif, 004_main_model_run_dissertation.R) and the layer the land-cover evaluation used
# (TU_landcover_500m.tif, 300_swe_evaluation_20210612_dissertation.R)
def crop(name):
    with rasterio.open(f"{P}/input/template/{name}") as r:
        c0 = (prof["transform"].c - r.transform.c) / 500
        r0 = (r.transform.f - prof["transform"].f) / 500
        assert abs(c0 - round(c0)) < 0.01 and abs(r0 - round(r0)) < 0.01, (c0, r0)  # same 500 m grid
        a = np.array(r.read(1)[round(r0):round(r0) + tem.shape[0], round(c0):round(c0) + tem.shape[1]], dtype="float32")
    a[~inside | (a < 1) | (a > 3)] = 0
    return a.astype("uint8")


lp = dict(prof, dtype="uint8", nodata=0, predictor=1)
for name, dst in [("Landcover_SNM_500m_t3.tif", "land_cover_model_500m.tif"), ("TU_landcover_500m.tif", "land_cover_evaluation_500m.tif")]:
    lc = crop(name)
    with rasterio.open(f"{out}/predictors/{dst}", "w", **lp) as w:
        w.write(lc, 1)
    v = lc[lc > 0]
    print(dst, {n: round(float((v == k).mean() * 100), 1) for k, n in [(1, "other"), (2, "alpine"), (3, "forest")]})
print("predictors:", len(os.listdir(f"{out}/predictors")))
