"""Fast combiner for CSV / DBF / SHP / BIB files.

pip install duckdb xlsxwriter pyshp dbfread "bibtexparser<2"

MODE:
  "duckdb" - one database file, one table per input file (fastest)
  "excel"  - one .xlsx per input file, several files at once
"""
import csv
import os
import re
import tempfile
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

MODE = "duckdb"
WORKERS = max(1, min(4, (os.cpu_count() or 2) - 1))  # lower this if RAM runs out
MAX_ROWS = 1_048_576
MAX_COLS = 16_384
SUPPORTED = {".csv", ".dbf", ".shp", ".bib"}


def find_files(root, out_dir):
    files = [p for p in root.rglob("*")
             if p.is_file() and p.suffix.lower() in SUPPORTED
             and out_dir not in p.parents]
    shp = {(p.parent, p.stem.lower()) for p in files if p.suffix.lower() == ".shp"}
    return sorted(p for p in files
                  if not (p.suffix.lower() == ".dbf" and (p.parent, p.stem.lower()) in shp))


def csv_encoding(path):
    """Check the whole file, in chunks, for valid UTF-8."""
    try:
        with open(path, encoding="utf-8-sig") as f:
            while f.read(1 << 22):
                pass
        return "utf-8-sig"
    except UnicodeDecodeError:
        return "latin-1"


def rows_of(path):
    """Yield the header row, then every data row."""
    ext = path.suffix.lower()
    if ext == ".csv":
        with open(path, encoding=csv_encoding(path), newline="") as f:
            sample = f.read(65536)
            f.seek(0)
            try:
                dialect = csv.Sniffer().sniff(sample, delimiters=",;\t|")
            except csv.Error:
                dialect = csv.excel
            yield from csv.reader(f, dialect)
    elif ext == ".dbf":
        from dbfread import DBF
        table = DBF(str(path), load=False, char_decode_errors="replace")
        yield table.field_names
        for record in table:
            yield list(record.values())
    elif ext == ".shp":
        import shapefile
        with shapefile.Reader(str(path), encodingErrors="replace") as reader:
            yield [f[0] for f in reader.fields if f[0] != "DeletionFlag"]
            for record in reader.iterRecords():
                yield list(record)
    else:  # .bib
        import bibtexparser
        entries = bibtexparser.loads(
            path.read_text(encoding="utf-8-sig", errors="replace")).entries
        fields = sorted({k for e in entries for k in e})
        if fields:
            yield fields
            for e in entries:
                yield [e.get(k, "") for k in fields]


def unique_name(stem, used, limit):
    clean = re.sub(r"\W+", "_", stem).strip("_")[:limit] or "data"
    name, n = clean, 2
    while name.lower() in used:
        suffix = f"_{n}"
        name, n = clean[:limit - len(suffix)] + suffix, n + 1
    used.add(name.lower())
    return name


# ---------- DuckDB ----------
def quote(text):
    return "'" + str(text).replace("'", "''") + "'"


def load_table(con, table, path, encoding, delim=None):
    # all_varchar keeps codes such as 028 exactly as written
    options = f"header=true, all_varchar=true, encoding={quote(encoding)}"
    if delim:
        options += f", delim={quote(delim)}, quote='\"'"
    con.execute(f'CREATE TABLE "{table}" AS SELECT * FROM read_csv(?, {options})', [str(path)])
    return con.execute(f'SELECT count(*) FROM "{table}"').fetchone()[0]


def run_duckdb(root, files, out_dir):
    import duckdb
    db = out_dir / "combined.duckdb"
    db.unlink(missing_ok=True)
    con = duckdb.connect(str(db))
    used, report = {"import_report"}, []
    for i, path in enumerate(files, 1):
        table = unique_name(path.stem, used, 60)
        start = time.time()
        try:
            if path.suffix.lower() == ".csv":
                enc = "utf-8" if csv_encoding(path) == "utf-8-sig" else "latin-1"
                rows = load_table(con, table, path, enc)
            else:  # convert to a temporary CSV, then bulk load
                with tempfile.TemporaryDirectory(dir=out_dir) as tmp:
                    part = Path(tmp) / "part.csv"
                    with open(part, "w", encoding="utf-8", newline="") as f:
                        csv.writer(f).writerows(rows_of(path))
                    rows = load_table(con, table, part, "utf-8", ",")
            status = "OK"
        except Exception as error:
            rows, status = 0, f"FAILED: {error}"[:1000]
        report.append((str(path.relative_to(root)), table, rows, status))
        print(f"[{i}/{len(files)}] {path.name}: {rows:,} rows, "
              f"{time.time() - start:.1f}s, {status[:200]}", flush=True)
    con.execute("CREATE TABLE import_report(file VARCHAR, table_name VARCHAR, "
                "row_count BIGINT, status VARCHAR)")
    if report:
        con.executemany("INSERT INTO import_report VALUES (?,?,?,?)", report)
    con.close()
    print("Database:", db)


# ---------- Excel ----------
def to_excel(path, target):
    import xlsxwriter
    wb = xlsxwriter.Workbook(str(target), {
        "constant_memory": True, "strings_to_formulas": False,
        "strings_to_urls": False, "nan_inf_to_errors": True,
        "default_date_format": "yyyy-mm-dd"})
    wb.use_zip64()
    rows = rows_of(path)
    header = next(rows, [])[:MAX_COLS]
    sheet, r, total, part = None, MAX_ROWS, 0, 0

    def clean(row):
        return [v[:32767] if isinstance(v, str) else v for v in row[:MAX_COLS]]

    for row in rows:
        if r >= MAX_ROWS:
            part += 1
            sheet = wb.add_worksheet(f"data_{part}")
            sheet.write_row(0, 0, clean(header))
            r = 1
        sheet.write_row(r, 0, clean(row))
        r += 1
        total += 1
    if sheet is None:
        wb.add_worksheet("data_1").write_row(0, 0, clean(header))
    wb.close()
    return total


def run_excel(root, files, out_dir):
    used = set()
    jobs = {p: out_dir / (unique_name(p.stem, used, 100) + ".xlsx") for p in files}
    with ProcessPoolExecutor(max_workers=WORKERS) as pool:
        # biggest files first, so workers stay busy
        futures = {pool.submit(to_excel, p, jobs[p]): p
                   for p in sorted(files, key=lambda p: -p.stat().st_size)}
        for i, future in enumerate(as_completed(futures), 1):
            path = futures[future]
            try:
                print(f"[{i}/{len(files)}] {path.name}: {future.result():,} rows", flush=True)
            except Exception as error:
                print(f"[{i}/{len(files)}] {path.name}: FAILED: {error}", flush=True)
    print("Excel files in:", out_dir)


def main():
    root = Path(input("Data folder path:\n").strip().strip('"')).resolve()
    if not root.is_dir():
        print("Folder does not exist.")
        return
    out_dir = root / "combined_output"
    out_dir.mkdir(exist_ok=True)
    files = find_files(root, out_dir)
    print(f"{len(files)} files to process")
    start = time.time()
    {"duckdb": run_duckdb, "excel": run_excel}[MODE](root, files, out_dir)
    print(f"Total: {(time.time() - start) / 60:.1f} minutes")


if __name__ == "__main__":
    main()