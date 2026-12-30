"""Makes a new, clean folder for GitHub. Your original files are only read, never changed.

Put this file and the "github_templates" folder inside your data folder, then run it.
Needs pandas (pip install pandas).
"""
import shutil
from pathlib import Path

import pandas as pd

KIT = Path(__file__).resolve().parent
TEMPLATES = KIT / "github_templates"
# the data folder is wherever final/1_villages.csv is (this folder or one above it)
RAW = next((p for p in [KIT, *KIT.parents] if (p / "final" / "1_villages.csv").exists()), None)
if RAW is None:
    raise SystemExit("Could not find final/1_villages.csv. Put this script in your data folder.")

OUT = RAW / "ap-rural-roads-study"
DATA, CODE, PREP, RESULTS = OUT / "data", OUT / "code", OUT / "code" / "data_preparation", OUT / "results"
for folder in (DATA, CODE, PREP, RESULTS):
    folder.mkdir(parents=True, exist_ok=True)

dictionary = []


def find(pattern):
    hits = [p for p in RAW.rglob(pattern) if OUT not in p.parents]
    return sorted(hits)[0] if hits else None


def save(table, file, columns):
    """columns: list of (name in code, plain name, meaning), in output order."""
    table = table[[old for old, _, _ in columns]].copy()
    table.columns = [new for _, new, _ in columns]
    table.to_csv(DATA / file, index=False, encoding="utf-8")
    dictionary.extend((file, new, meaning, old) for old, new, meaning in columns)
    print(f"  {file}: {len(table):,} rows, {(DATA / file).stat().st_size / 1e6:.1f} MB")


print("Writing data files")
villages = pd.read_csv(RAW / "final" / "1_villages.csv", dtype={"shrid2": str})
lights = pd.read_csv(RAW / "final" / "2_lights.csv", dtype={"shrid2": str})

cross_file = RAW / "combined_output" / "village_cross_section.csv"
needed = ["shrid2", "secc_roof_mat_solid_share", "secc_wall_mat_solid_share", "secc_cons_pc_rural",
          "secc_cons_secc_pov_rate_rural", "secc_inc_source_cultiv_share", "secc_inc_source_manlab_share",
          "ant_total_hhd_having_piped_water_con", "ant_total_hhd", "pc01_vd_p_sch", "pc01_pca_tot_p",
          "pc11_vd_p_sch_gov", "pc11_vd_p_sch_priv", "pc11_pca_tot_p"]
for yy in ("01", "11"):
    for s in "mf":
        needed += [f"pc{yy}_pca_tot_work_{s}"] + [f"pc{yy}_pca_{m}_{j}_{s}"
                                                  for m in ("main", "marg") for j in ("hh", "ot")]
cross = pd.read_csv(cross_file, usecols=needed, dtype={"shrid2": str}, low_memory=False)
cross = cross.drop_duplicates("shrid2").set_index("shrid2")
cross = cross.apply(pd.to_numeric, errors="coerce").reindex(villages["shrid2"]).reset_index()


def share(top, bottom):
    return top / bottom.where(bottom != 0)


# ---- village profile ----
for yy in ("01", "11"):
    for s, sex in (("m", "male"), ("f", "female")):
        total = cross[f"pc{yy}_pca_tot_work_{s}"]
        for job, name in (("hh", "home_industry"), ("ot", "other_work")):
            count = cross[f"pc{yy}_pca_main_{job}_{s}"] + cross[f"pc{yy}_pca_marg_{job}_{s}"]
            villages[f"{name}_{sex}_20{yy}"] = share(count, total).values

villages["group_census"] = villages["group_census"].map(
    {"upgraded": "upgraded_2002_to_2009", "no_upgrade": "no_recorded_upgrade"})

profile = [("shrid2", "village_code", "SHRUG village ID"),
           ("district", "district", "District"),
           ("subdistrict", "subdistrict", "Subdistrict (mandal)"),
           ("village", "village_name", "Village name"),
           ("upgrade_year", "road_upgrade_year", "Year the road upgrade was finished; blank if none recorded"),
           ("group_census", "comparison_group", "Group used in the 2001 to 2011 comparison; blank if in neither")]
for y in ("2001", "2011"):
    profile.append((f"population_{y}", f"people_{y}", f"People living in the village, {y}"))
    for sex in ("male", "female"):
        profile += [
            (f"literacy_{sex}_{y}", f"share_{sex}s_who_can_read_{y}",
             f"Share of {sex}s aged 7+ who can read and write, {y} (0.4 means 40 in 100)"),
            (f"cultivator_{sex}_{y}", f"share_{sex}_workers_farming_own_land_{y}",
             f"Share of {sex} workers farming their own or rented land, {y}"),
            (f"farm_labour_{sex}_{y}", f"share_{sex}_workers_doing_farm_work_for_wages_{y}",
             f"Share of {sex} workers doing farm work for wages, {y}"),
            (f"home_industry_{sex}_{y}", f"share_{sex}_workers_in_home_industry_{y}",
             f"Share of {sex} workers in home-based industry, {y}"),
            (f"other_work_{sex}_{y}", f"share_{sex}_workers_in_other_jobs_{y}",
             f"Share of {sex} workers in other jobs such as trade, services and factories, {y}")]
    profile.append((f"irrigated_{y}", f"share_farmland_irrigated_{y}", f"Share of farmland that gets irrigation water, {y}"))
save(villages, "village_profile_2001_2011.csv", profile)

# ---- living standards ----
living = pd.DataFrame({
    "shrid2": cross["shrid2"],
    "solid_roof_2012": cross["secc_roof_mat_solid_share"],
    "solid_walls_2012": cross["secc_wall_mat_solid_share"],
    "consumption_2012": cross["secc_cons_pc_rural"],
    "poverty_rate_2012": cross["secc_cons_secc_pov_rate_rural"],
    "income_farming_2012": cross["secc_inc_source_cultiv_share"],
    "income_manual_2012": cross["secc_inc_source_manlab_share"],
    "piped_water_2020": share(cross["ant_total_hhd_having_piped_water_con"], cross["ant_total_hhd"]),
    "schools_2001": share(1000 * cross["pc01_vd_p_sch"], cross["pc01_pca_tot_p"]),
    "schools_2011": share(1000 * (cross["pc11_vd_p_sch_gov"] + cross["pc11_vd_p_sch_priv"]), cross["pc11_pca_tot_p"]),
})
save(living, "village_living_standards.csv", [
    ("shrid2", "village_code", "SHRUG village ID"),
    ("solid_roof_2012", "share_homes_with_solid_roof_2012", "Share of homes with a solid roof, 2012"),
    ("solid_walls_2012", "share_homes_with_solid_walls_2012", "Share of homes with solid walls, 2012"),
    ("consumption_2012", "spending_per_person_rupees_2012", "Estimated spending per person, rupees a year, 2012"),
    ("poverty_rate_2012", "share_people_below_poverty_line_2012", "Share of people below the poverty line, 2012"),
    ("income_farming_2012", "share_households_earning_from_farming_2012", "Share of households earning mainly from farming, 2012"),
    ("income_manual_2012", "share_households_earning_from_manual_labour_2012", "Share of households earning mainly from manual labour, 2012"),
    ("piped_water_2020", "share_households_with_piped_water_2020", "Share of households with piped water, 2020"),
    ("schools_2001", "primary_schools_per_1000_people_2001", "Primary schools per 1,000 people, 2001"),
    ("schools_2011", "primary_schools_per_1000_people_2011", "Primary schools per 1,000 people, 2011")])

# ---- yearly files ----
save(lights, "night_light_by_year.csv", [
    ("village_id", "village_number", "Short number for the village"),
    ("shrid2", "village_code", "SHRUG village ID"),
    ("road_id", "road_number", "Number of the upgraded road"),
    ("first_treat", "road_upgrade_year", "Year the road upgrade was finished"),
    ("year", "year", "Year"),
    ("light", "night_light_total", "Total night-time light seen by satellite"),
    ("log_light", "night_light_log", "Natural log of (night light + 1), used in the analysis")])
study = set(lights["shrid2"])

pm_file = find("pm25_shrid.csv")
if pm_file is None:
    print("  NOT FOUND: pm25_shrid.csv (air pollution is left out)")
else:
    parts = pd.read_csv(pm_file, usecols=["shrid2", "year", "pm25_mean"], dtype={"shrid2": str}, chunksize=500_000)
    pm = pd.concat(c[c["shrid2"].isin(study)] for c in parts).sort_values(["shrid2", "year"])
    save(pm, "air_pollution_by_year.csv", [
        ("shrid2", "village_code", "SHRUG village ID"), ("year", "year", "Year"),
        ("pm25_mean", "air_pollution_pm25", "Average fine-particle air pollution (PM2.5); higher is dirtier")])

green_file = find("ap_village_greenness*.csv")
if green_file is None:
    print("  NOT FOUND: ap_village_greenness.csv (greenness is left out)")
else:
    green = pd.read_csv(green_file, usecols=["shrid2", "year", "mean"], dtype={"shrid2": str})
    green = green[green["shrid2"].isin(study)].sort_values(["shrid2", "year"])
    save(green, "crop_greenness_by_year.csv", [
        ("shrid2", "village_code", "SHRUG village ID"), ("year", "year", "Year"),
        ("mean", "crop_greenness_ndvi", "Highest greenness (NDVI) from June to November, averaged over the village")])

pd.DataFrame(dictionary, columns=["file", "column", "meaning", "name_used_in_code"]).to_csv(
    DATA / "what_each_column_means.csv", index=False, encoding="utf-8-sig")

# ---- references ----
bibs = [p for p in sorted(RAW.rglob("*.bib")) if OUT not in p.parents and p.name != "references.bib"]
(DATA / "data_sources.bib").write_text(
    "\n\n".join(p.read_text(encoding="utf-8-sig", errors="replace") for p in bibs), encoding="utf-8")

# ---- code and notes ----
print("Copying code")
if TEMPLATES.exists():
    for name in ("load_data.R", "1_main_results.R", "2_other_outcomes.R", "3_supporting_document.R"):
        shutil.copy(TEMPLATES / name, CODE / name)
    shutil.copy(TEMPLATES / "download_crop_greenness.js", PREP / "download_crop_greenness.js")
    shutil.copy(TEMPLATES / "DATA_LICENCE.md", DATA / "DATA_LICENCE.md")
    shutil.copy(TEMPLATES / "README.md", OUT / "README.md")
    shutil.copy(Path(__file__), PREP / "make_plain_language_data.py")

for old, new in (("combine.py", "combine_raw_files.py"), ("build_master.py", "build_village_dataset.py"),
                 ("make_final.py", "build_study_files.py"), ("ap_data.py", "cut_village_map.py")):
    source = RAW / old
    if not source.exists():
        print(f"  NOT FOUND: {old}")
        continue
    shutil.copy(source, PREP / new)
    if "Users\\" in source.read_text(encoding="utf-8", errors="replace"):
        print(f"  CHECK: {new} contains a folder path from your computer. Remove it before uploading.")

(OUT / ".gitignore").write_text(".Rhistory\n.RData*\n.Rproj.user/\n__pycache__/\n", encoding="utf-8")
print("\nDone:", OUT)
print("Next: open code/3_supporting_document.R in that folder and click Source to fill 'results'.")
