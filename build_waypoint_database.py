"""Usage: python3 build_waypoint_database.py path/to/waypoint_md.csv
Uses only existing CSV columns; SQLite database is written beside this script.
"""
import csv
import sqlite3
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent
HOSPITAL = ['facility_id', 'facility_name', 'citytown', 'state', 'lat', 'lng',
            'address', 'zip_code', 'countyparish', 'telephone_number',
            'hospital_type', 'hospital_ownership', 'hospital_overall_rating',
            'hospital_overall_rating_footnote', 'emergency_services']
MEASURE = ['measure_id', 'measure_name', 'measure_direction']
RESULT = ['facility_id', 'measure_id', 'score', 'compared_to_national',
          'denominator', 'lower_estimate', 'higher_estimate', 'footnote',
          'start_date', 'end_date', 'score_raw', 'evidence_available',
          'number_of_patients', 'number_of_patients_returned']
REAL = {'lat','lng','score','denominator','lower_estimate','higher_estimate',
        }
INTEGER = {'hospital_overall_rating','evidence_available'}

def convert(k, v):
    if v == 'NA': return None
    if k == 'evidence_available':
        if v not in ('TRUE', 'FALSE'): raise ValueError(v)
        return int(v == 'TRUE')
    if k in REAL: return float(v) if v else None
    if k in INTEGER: return int(v) if v else None
    return v

def main(source):
    with Path(source).open(newline='') as f:
        reader = csv.DictReader(f)
        headers = reader.fieldnames
        assert set(headers) == set(HOSPITAL + MEASURE + RESULT)
        rows = [{k:convert(k,v) for k,v in r.items()} for r in reader]
    # Check that splitting the table will not discard conflicting information.
    unique = {}
    for table, cols, key in [('hospitals',HOSPITAL,'facility_id'),
                             ('measures',MEASURE,'measure_id')]:
        unique[table] = {}
        for r in rows:
            values = tuple(r[c] for c in cols)
            previous = unique[table].setdefault(r[key], values)
            if previous != values:
                raise ValueError(f'Conflicting {table} attributes for {r[key]}')
    path = ROOT/'waypoint.sqlite'
    if path.exists():
        raise FileExistsError(f'{path} already exists; choose a backup before rebuilding')
    con = sqlite3.connect(path)
    try:
        con.executescript((ROOT/'schema.sql').read_text())
        with con:
            for table, cols, records in [
                ('hospitals',HOSPITAL,unique['hospitals'].values()),
                ('measures',MEASURE,unique['measures'].values()),
                ('hospital_results',RESULT,[tuple(r[c] for c in RESULT) for r in rows])]:
                con.executemany(f"INSERT INTO {table} ({','.join(cols)}) VALUES ({','.join('?' for _ in cols)})",records)
        assert con.execute('PRAGMA foreign_key_check').fetchall() == []
        assert con.execute('SELECT COUNT(*) FROM waypoint_md').fetchone()[0] == len(rows)
        con.row_factory = sqlite3.Row
        actual = [dict(r) for r in con.execute('SELECT * FROM waypoint_md')]
        order = lambda r: (r['facility_id'],r['measure_id'],r['start_date'],r['end_date'])
        assert sorted(actual,key=order) == sorted(rows,key=order), 'Reconstruction mismatch'
        print('Verified lossless reconstruction of all 30 columns.')
        for table in ['hospitals','measures','hospital_results']:
            print(table,con.execute(f'SELECT COUNT(*) FROM {table}').fetchone()[0])
        print(path)
    finally:
        con.close()

if __name__ == '__main__':
    if len(sys.argv) != 2: raise SystemExit(__doc__)
    main(sys.argv[1])
