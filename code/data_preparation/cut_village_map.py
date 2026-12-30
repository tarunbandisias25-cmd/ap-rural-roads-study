from pathlib import Path
import geopandas as gpd
import pandas as pd

HERE = Path(__file__).resolve().parent

def number(column):
    return pd.to_numeric(column, errors="coerce").astype("Int64")

def find(name):
    return next(HERE.glob(f"shrug-shrid*/**/{name}"))

# 1. take the village code from the end of shrid2
names = pd.read_csv(find("shrid_loc_names.csv"), usecols=["shrid2"], dtype=str)
key = names[names["shrid2"].str.match(r"^11-28-\d+-\d+-\d+$")].copy()
key["code"] = number(key["shrid2"].str.split("-").str[-1])

# 2. read the map and keep Andhra Pradesh
print("Reading the map (this can take a few minutes)")
g = gpd.read_file(next(HERE.glob("shrug-pc11-village-poly*/**/village_modified.shp")))
g = g[number(g["pc11_s_id"]) == 28].copy()
g["code"] = number(g["pc11_tv_id"])
if g.crs is None:
    g = g.set_crs(4326)
g = g.to_crs(4326)

# 3. match, and join pieces of the same village
ap = g.merge(key, on="code")[["shrid2", "geometry"]].dissolve(by="shrid2", as_index=False)

# 4. check: is each shape where SHRUG says the village is?
spots = pd.read_csv(find("shrid2_spatial_stats.csv"), usecols=["shrid2", "latitude", "longitude"])
check = ap.merge(spots, on="shrid2")
middle = check.geometry.representative_point()
km = 111 * ((middle.y - check["latitude"])**2 + ((middle.x - check["longitude"]) * 0.96)**2)**0.5
good = check.loc[km <= 5, "shrid2"]
ap = ap[ap["shrid2"].isin(good)]
ap.to_file(HERE / "ap_villages.shp")

mine = pd.read_csv(HERE / "final" / "1_villages.csv", usecols=["shrid2"])
print("Typical gap between shape and recorded location (km):", round(km.median(), 2))
print("Matches within 5 km:", len(good), "of", len(check))
print("Your study villages found on the map:", mine["shrid2"].isin(ap["shrid2"]).sum(), "of", len(mine))