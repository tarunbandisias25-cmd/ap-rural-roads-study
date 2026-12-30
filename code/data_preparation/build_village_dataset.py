"""Build the Andhra Pradesh village datasets from combined.duckdb.

Outputs (in combined_output/):
  village_cross_section.csv  one row per village, all census/SECC/Antyodaya/PMGSY columns
  master_panel.csv           one row per village per year: lights, PM2.5, treatment
Put this file in your data folder (next to combine.py) and run it.
"""
from pathlib import Path

import duckdb

DB = Path(__file__).resolve().parent / "combined_output" / "combined.duckdb"

PRESENT_AP_ONLY = True          # False keeps Telangana too (undivided AP)
LIGHTS = "median-masked"        # try "average-masked" as a robustness check

# table -> prefix added to its column names (avoids duplicate names)
SOURCES = {
    "pc01_pca_clean_shrid": "",
    "pc11_pca_clean_shrid": "",
    "pc01_vd_clean_shrid": "",
    "pc11_vd_clean_shrid": "",
    "secc_rural_shrid": "secc_",
    "secc_cons_rural_shrid": "secc_cons_",
    "antyodaya_shrid": "ant_",
    "pmgsy_2015_shrid": "",
}


def columns(con, table):
    return [r[0] for r in con.execute(f'DESCRIBE "{table}"').fetchall()]


def typed_columns(con, table, prefix):
    """SQL for each column, converted to a number when every value is numeric."""
    cols = [c for c in columns(con, table) if c != "shrid2"]
    checks = ", ".join(f'count("{c}") = count(TRY_CAST("{c}" AS DOUBLE))' for c in cols)
    numeric = con.execute(f'SELECT {checks} FROM "{table}" WHERE shrid2 LIKE \'11-28-%\'').fetchone()
    out = []
    for c, is_number in zip(cols, numeric):
        name = c if c.startswith(prefix) else prefix + c
        expr = f'TRY_CAST(t."{c}" AS DOUBLE)' if is_number else f't."{c}"'
        out.append(f'{expr} AS "{name}"')
    return out


def main():
    if not DB.exists():
        raise SystemExit(f"Database not found: {DB}")
    con = duckdb.connect(str(DB))
    out = DB.parent

    district = ("AND TRY_CAST(split_part(shrid2, '-', 3) AS INT) BETWEEN 542 AND 554"
                if PRESENT_AP_ONLY else "")
    con.execute(f"""CREATE OR REPLACE TEMP TABLE villages AS
        SELECT DISTINCT ON (shrid2) * FROM shrid_loc_names
        WHERE shrid2 LIKE '11-28-%' {district}""")

    print("Districts kept (check these are right):")
    for name, n in con.execute(
            "SELECT district_name, count(*) FROM villages GROUP BY 1 ORDER BY 1").fetchall():
        print(f"  {name}: {n:,}")

    # ---------- cross-section ----------
    con.execute("CREATE OR REPLACE TEMP TABLE cross_section AS SELECT * FROM villages")
    for table, prefix in SOURCES.items():
        select = ", ".join(typed_columns(con, table, prefix))
        con.execute(f"""CREATE OR REPLACE TEMP TABLE cross_section AS
            SELECT v.*, {select} FROM cross_section v
            LEFT JOIN (SELECT DISTINCT ON (shrid2) * FROM "{table}") t USING (shrid2)""")
        matched = con.execute(f"""SELECT count(*) FROM villages
            SEMI JOIN "{table}" USING (shrid2)""").fetchone()[0]
        print(f"Merged {table}: {matched:,} villages matched")

    con.execute("""CREATE OR REPLACE TEMP TABLE treatment AS
        SELECT shrid2,
          CASE WHEN road_comp_date_upg IS NOT NULL THEN 'treated'
               WHEN road_sanc_year_upg IS NOT NULL THEN 'sanctioned_not_completed'
               ELSE 'no_upgrade_road' END AS treat_group,
          CASE WHEN road_comp_date_upg IS NOT NULL
                    THEN year(TRY_CAST(CAST(road_comp_date_upg AS VARCHAR) AS DATE))
               WHEN road_sanc_year_upg IS NOT NULL THEN 0 END AS first_treat,
          road_name_upg
        FROM cross_section""")

    con.execute(f"COPY cross_section TO '{(out / 'village_cross_section.csv').as_posix().replace(chr(39), chr(39)*2)}' (HEADER)")

    # ---------- panel ----------
    con.execute(f"""CREATE OR REPLACE TEMP TABLE lights AS
        SELECT shrid2, CAST(TRY_CAST(year AS DOUBLE) AS INT) AS year,
               any_value(TRY_CAST(viirs_annual_sum AS DOUBLE)) AS light_sum,
               any_value(TRY_CAST(viirs_annual_mean AS DOUBLE)) AS light_mean
        FROM viirs_annual_shrid SEMI JOIN villages USING (shrid2)
        WHERE category = '{LIGHTS}' GROUP BY 1, 2""")
    con.execute("""CREATE OR REPLACE TEMP TABLE air AS
        SELECT shrid2, CAST(TRY_CAST(year AS DOUBLE) AS INT) AS year,
               any_value(TRY_CAST(pm25_mean AS DOUBLE)) AS pm25_mean
        FROM pm25_shrid SEMI JOIN villages USING (shrid2) GROUP BY 1, 2""")

    wanted = ["pc11_pca_tot_p", "pc11_pca_no_hh", "pc11_pca_p_ill", "pc11_pca_p_sc",
              "pc11_pca_p_st", "pc11_pca_main_cl_p", "pc11_pca_main_al_p",
              "secc_roof_mat_solid_share", "secc_wall_mat_solid_share",
              "secc_cons_pc_rural"]
    have = columns(con, "cross_section")
    controls = [c for c in wanted if c in have]
    if len(controls) < len(wanted):
        print("Controls not found (skipped):", sorted(set(wanted) - set(controls)))
    control_sql = "".join(f', x."{c}"' for c in controls)

    con.execute(f"""CREATE OR REPLACE TEMP TABLE panel AS
        WITH years AS (SELECT DISTINCT year FROM lights),
             ids AS (SELECT shrid2, row_number() OVER (ORDER BY shrid2) AS village_id
                     FROM villages)
        SELECT i.village_id, i.shrid2, v.district_name, v.subdistrict_name, v.village_name,
               y.year, l.light_sum, l.light_mean, ln(l.light_sum + 1) AS log_light,
               a.pm25_mean, t.treat_group, t.first_treat, t.road_name_upg{control_sql}
        FROM ids i CROSS JOIN years y
        JOIN villages v USING (shrid2)
        JOIN treatment t USING (shrid2)
        JOIN cross_section x USING (shrid2)
        LEFT JOIN lights l ON l.shrid2 = i.shrid2 AND l.year = y.year
        LEFT JOIN air a ON a.shrid2 = i.shrid2 AND a.year = y.year
        ORDER BY i.village_id, y.year""")
    con.execute(f"COPY panel TO '{(out / 'master_panel.csv').as_posix().replace(chr(39), chr(39)*2)}' (HEADER)")

    rows, n, first, last = con.execute(
        "SELECT count(*), count(DISTINCT shrid2), min(year), max(year) FROM panel").fetchone()
    print(f"\nPanel: {rows:,} rows, {n:,} villages, {first}-{last}")
    print("\nTREATMENT CHECK (villages by group and completion year):")
    for group, year, count in con.execute(
            "SELECT treat_group, first_treat, count(*) FROM treatment "
            "GROUP BY 1, 2 ORDER BY 1, 2").fetchall():
        print(f"  {group:26} {year if year is not None else '-'}: {count:,}")


if __name__ == "__main__":
    main()