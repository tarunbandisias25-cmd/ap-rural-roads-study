"""Creates the 'final' folder with only what the report needs.

Put this in your data folder (next to build_master.py) and run it.
Needs: combined_output/village_cross_section.csv and SHRUG's dmsp_shrid.csv.
"""
import csv
from pathlib import Path

import duckdb

HERE = Path(__file__).resolve().parent
CROSS = HERE / "combined_output" / "village_cross_section.csv"
FINAL = HERE / "final"

# (name in final file, formula from your columns, plain meaning)
VARIABLES = [
    ("shrid2", "shrid2", "Village ID used by SHRUG"),
    ("district", "district_name", "District (13-district map)"),
    ("subdistrict", "subdistrict_name", "Subdistrict (mandal)"),
    ("village", "village_name", "Village name"),
    ("upgrade_year", "year(TRY_CAST(left(road_comp_date_upg, 10) AS DATE))",
     "Year the PMGSY road upgrade was completed; blank if none recorded"),
    ("group_census",
     """CASE WHEN year(TRY_CAST(left(road_comp_date_upg, 10) AS DATE)) BETWEEN 2002 AND 2009 THEN 'upgraded'
             WHEN road_comp_date_upg IS NULL AND road_sanc_year_upg IS NULL THEN 'no_upgrade' END""",
     "Groups for the census comparison: upgraded 2002-2009, or no recorded upgrade"),
]

for y, yy in (("2001", "01"), ("2011", "11")):
    p = f"pc{yy}_pca_"
    n = lambda c, p=p: f"TRY_CAST({p}{c} AS DOUBLE)"
    VARIABLES.append((f"population_{y}", n("tot_p"), f"People in the village, Census {y}"))
    for sex, label in (("m", "male"), ("f", "female")):
        VARIABLES += [
            (f"literacy_{label}_{y}",
             f"{n(sex + '_lit')} / NULLIF({n('tot_' + sex)} - {n(sex + '_06')}, 0)",
             f"Share of {label}s aged 7+ who can read and write, {y}"),
            (f"cultivator_{label}_{y}",
             f"({n('main_cl_' + sex)} + {n('marg_cl_' + sex)}) / NULLIF({n('tot_work_' + sex)}, 0)",
             f"Share of {label} workers who farm their own or leased land, {y}"),
            (f"farm_labour_{label}_{y}",
             f"({n('main_al_' + sex)} + {n('marg_al_' + sex)}) / NULLIF({n('tot_work_' + sex)}, 0)",
             f"Share of {label} workers who do farm work for wages, {y}"),
        ]

VARIABLES += [
    ("irrigated_2001",
     "TRY_CAST(pc01_vd_tot_irr AS DOUBLE) / NULLIF(TRY_CAST(pc01_vd_tot_irr AS DOUBLE) + TRY_CAST(pc01_vd_un_irr AS DOUBLE), 0)",
     "Share of farmed land that is irrigated, 2001"),
    ("irrigated_2011",
     "TRY_CAST(pc11_vd_land_src_irr AS DOUBLE) / NULLIF(TRY_CAST(pc11_vd_land_src_irr AS DOUBLE) + TRY_CAST(pc11_vd_land_un_irr AS DOUBLE), 0)",
     "Share of farmed land that is irrigated, 2011"),
    ("solid_roof_2012", "TRY_CAST(secc_roof_mat_solid_share AS DOUBLE)",
     "Share of households with a solid roof, SECC 2012 (measured AFTER most upgrades)"),
    ("consumption_2012", "TRY_CAST(secc_cons_pc_rural AS DOUBLE)",
     "Estimated rural consumption per person, SECC 2012 (measured AFTER most upgrades)"),
]

LIGHT_VARIABLES = [
    ("village_id", "Number for each village (R needs a number)"),
    ("road_id", "Number for each road, used to cluster standard errors"),
    ("first_treat", "Year the upgrade was completed"),
    ("year", "Year of the night-light image"),
    ("light", "Total night light in the village (DMSP, calibrated, averaged across satellites)"),
    ("log_light", "ln(light + 1), the main outcome"),
]


def q(path):
    return "'" + path.as_posix().replace("'", "''") + "'"


def main():
    if not CROSS.exists():
        raise SystemExit(f"Run build_master.py first. Missing: {CROSS}")
    FINAL.mkdir(exist_ok=True)
    con = duckdb.connect()
    con.execute(f"CREATE TABLE raw AS SELECT * FROM read_csv({q(CROSS)}, header=true, all_varchar=true)")
    select = ", ".join(f'{formula} AS "{name}"' for name, formula, _ in VARIABLES)
    con.execute(f"CREATE TABLE villages AS SELECT {select} FROM raw WHERE coalesce(town_name, '') = '' ORDER BY shrid2")
    con.execute(f"COPY villages TO {q(FINAL / '1_villages.csv')} (HEADER)")

    with open(FINAL / "3_variable_guide.csv", "w", newline="", encoding="utf-8-sig") as f:
        out = csv.writer(f)
        out.writerow(["file", "variable", "meaning"])
        out.writerows(("1_villages.csv", name, meaning) for name, _, meaning in VARIABLES)
        out.writerows(("2_lights.csv", name, meaning) for name, meaning in LIGHT_VARIABLES)

    print("Villages by census group:")
    for group, count in con.execute("SELECT group_census, count(*) FROM villages GROUP BY 1").fetchall():
        print(f"  {group or 'not used'}: {count:,}")

    found = list(HERE.rglob("dmsp_shrid.csv"))
    if not found:
        print("\ndmsp_shrid.csv NOT FOUND. Download SHRUG DMSP night lights, unzip here, run again.")
        return
    con.execute(f"""COPY (
        WITH t AS (
            SELECT r.shrid2,
                   row_number() OVER (ORDER BY r.shrid2) AS village_id,
                   dense_rank() OVER (ORDER BY district_name, road_name_upg) AS road_id,
                   year(TRY_CAST(left(road_comp_date_upg, 10) AS DATE)) AS first_treat
            FROM raw r WHERE road_comp_date_upg IS NOT NULL AND coalesce(town_name, '') = ''),
        l AS (
            SELECT shrid2, CAST(TRY_CAST(year AS DOUBLE) AS INT) AS year,
                   avg(TRY_CAST(dmsp_total_light_cal AS DOUBLE)) AS light
            FROM read_csv({q(found[0])}, header=true, all_varchar=true)
            WHERE shrid2 LIKE '11-28-%' GROUP BY 1, 2)
        SELECT t.village_id, t.shrid2, t.road_id, t.first_treat,
               l.year, l.light, ln(l.light + 1) AS log_light
        FROM t JOIN l USING (shrid2) WHERE t.first_treat >= 2002
        ORDER BY t.village_id, l.year) TO {q(FINAL / '2_lights.csv')} (HEADER)""")
    print("\nDone. Your files are in", FINAL)


if __name__ == "__main__":
    main()
