#!/usr/bin/env python3
"""Manually refresh the current Maryland snapshot. Standard library only.
python3 database/update_waypoint.py --db database/waypoint.sqlite --check
python3 database/update_waypoint.py --db database/waypoint.sqlite
No scheduler or background process is installed. See --help.
"""
import argparse
import datetime as dt
import json
import math
from pathlib import Path
import sqlite3
import sys
import time
import urllib.parse
import urllib.request

IDS = {'hospitals':'xubh-q36u','mortality':'ynj2-r877','readmissions':'632h-zaca'}
SELECTED = {
 'mortality': {'COMP_HIP_KNEE','Hybrid_HWM','MORT_30_AMI','MORT_30_CABG',
               'MORT_30_COPD','MORT_30_HF','MORT_30_PN','PSI_03','PSI_12'},
 'readmissions': {'EDAC_30_AMI','EDAC_30_HF','Hybrid_HWR','OP_35_ADM',
                  'READM_30_AMI','READM_30_COPD','READM_30_HF','READM_30_PN'}}
H = ['facility_id','facility_name','citytown','state','lat','lng','address',
     'zip_code','countyparish','telephone_number','hospital_type','hospital_ownership',
     'hospital_overall_rating','hospital_overall_rating_footnote','emergency_services']
M = ['measure_id','measure_name','measure_direction']
R = ['facility_id','measure_id','score','compared_to_national','denominator',
     'lower_estimate','higher_estimate','footnote','start_date','end_date',
     'score_raw','evidence_available','number_of_patients','number_of_patients_returned']
COLS = {'hospitals':H,'measures':M,'hospital_results':R}
KEYS = {'hospitals':['facility_id'],'measures':['measure_id'],
        'hospital_results':['facility_id','measure_id','start_date','end_date']}

def number(v):
    if v in (None,'','NA','Not Available','Not Applicable'): return None
    n = float(v)
    if not math.isfinite(n): raise ValueError(f'Invalid numeric value: {v}')
    return n

def download(name, folder):
    rows = []; total = None; offset = 0
    while True:
        query = urllib.parse.urlencode({'limit':500,'offset':offset,
            'conditions[0][property]':'state','conditions[0][value]':'MD',
            'conditions[0][operator]':'='})
        url = f'https://data.cms.gov/provider-data/api/1/datastore/query/{IDS[name]}/0?{query}'
        for attempt in range(4):
            try:
                req = urllib.request.Request(url,headers={'Accept':'application/json','User-Agent':'WaypointRefresh/1.0'})
                with urllib.request.urlopen(req,timeout=90) as response:
                    page = json.load(response)
                break
            except (OSError, ValueError):
                if attempt == 3: raise
                time.sleep(2 ** attempt)
        (folder/f'{name}_{offset}.json').write_text(json.dumps(page,indent=2))
        count = int(page['count'])
        if total is None: total = count
        if count != total: raise ValueError('API count changed during download; rerun')
        batch = page['results']
        if not batch: break
        if any(r['state'] != 'MD' for r in batch): raise ValueError('Unexpected state')
        rows.extend(batch); offset += len(batch)
        if offset >= total: break
    if not rows or len(rows) != total: raise ValueError(f'Incomplete {name} download')
    return rows

def keyed(rows, keys):
    result = {}
    for row in rows:
        key = tuple(row[k] for k in keys)
        if any(v is None or v == '' for v in key): raise ValueError('Missing key')
        if key in result: raise ValueError(f'Duplicate key: {key}')
        result[key] = row
    return result

def prepare(raw, existing):
    hospital_raw = {r['facility_id']:r for r in raw['hospitals']}
    if len(hospital_raw) != len(raw['hospitals']): raise ValueError('Duplicate hospital ID')
    results = []; measures = {}; used = set()
    for source, selected in SELECTED.items():
        found = {r['measure_id'] for r in raw[source]}
        if selected - found: raise ValueError(f'Measures missing/renamed: {selected-found}')
        for x in raw[source]:
            if x['measure_id'] not in selected: continue
            h = hospital_raw.get(x['facility_id'])
            if h is None: raise ValueError('Clinical hospital missing from general information')
            if h['hospital_type'] == 'Psychiatric': continue
            row = {k:x.get(k) for k in R}
            for k in ['score','denominator','lower_estimate','higher_estimate']:
                row[k] = number(x[k])
            for k in ['start_date','end_date']:
                dt.datetime.strptime(x[k],'%m/%d/%Y')
            row['score_raw'] = x['score']; row['evidence_available'] = int(row['score'] is not None)
            results.append(row); used.add(x['facility_id'])
            m = dict(measure_id=x['measure_id'],measure_name=x['measure_name'],measure_direction='lower')
            if m['measure_id'] in measures and measures[m['measure_id']] != m:
                raise ValueError('Conflicting measure names')
            measures[m['measure_id']] = m
    hospitals = []
    for fid in sorted(used):
        x = hospital_raw[fid]; row = {k:x[k] for k in H if k not in ('lat','lng')}
        row['hospital_overall_rating'] = number(x['hospital_overall_rating'])
        old = existing.get((fid,), {})
        same_address = all(old.get(k) == x[k] for k in ['address','citytown','state','zip_code'])
        row['lat'] = old.get('lat') if same_address else None
        row['lng'] = old.get('lng') if same_address else None
        hospitals.append(row)
    return {'hospitals':hospitals,'measures':list(measures.values()),'hospital_results':results}

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--db',type=Path,default=Path(__file__).resolve().parent/'waypoint.sqlite')
    parser.add_argument('--check',action='store_true',help='Download and report differences without modifying SQLite')
    parser.add_argument('--offline-dir',type=Path,help='Testing: directory of hospitals.json, mortality.json, readmissions.json API envelopes')
    args = parser.parse_args()
    if not args.db.is_file(): raise FileNotFoundError(args.db)
    stamp = dt.datetime.now(dt.timezone.utc).strftime('%Y%m%dT%H%M%S%fZ')
    folder = args.db.parent/'refresh_logs'/stamp; folder.mkdir(parents=True)
    con = sqlite3.connect(args.db.resolve().as_uri()+'?mode=rw',uri=True,timeout=30)
    con.row_factory = sqlite3.Row
    try:
        con.execute('PRAGMA foreign_keys=ON')
        # Reserve against concurrent writers while comparing and applying the snapshot.
        con.execute('BEGIN IMMEDIATE' if not args.check else 'BEGIN')
        old = {}
        for table, cols in COLS.items():
            if set(r['name'] for r in con.execute(f'PRAGMA table_info({table})')) != set(cols):
                raise ValueError(f'Unexpected schema: {table}')
            old[table] = keyed([dict(r) for r in con.execute(f'SELECT * FROM {table}')],KEYS[table])
        raw = {n:(json.loads((args.offline_dir/f'{n}.json').read_text())['results']
                  if args.offline_dir else download(n,folder)) for n in IDS}
        fresh = prepare(raw,old['hospitals']); report = {}
        for table in COLS:
            new = keyed(fresh[table],KEYS[table]); before = old[table]
            report[table] = {'added':len(new.keys()-before.keys()),
                'removed':len(before.keys()-new.keys()),
                'changed':sum(new[k]!=before[k] for k in new.keys() & before.keys())}
        changed = any(any(v.values()) for v in report.values())
        report['needs_geocoding'] = [r['facility_id'] for r in fresh['hospitals'] if r['lat'] is None or r['lng'] is None]
        report['mode'] = 'check' if args.check else 'update'
        report['changed'] = changed
        if changed and not args.check:
            backup = args.db.with_name(f'{args.db.stem}.backup_{stamp}.sqlite')
            with sqlite3.connect(args.db.resolve().as_uri()+'?mode=ro',uri=True) as src:
                with sqlite3.connect(backup) as dest: src.backup(dest)
            report['backup'] = str(backup)
            for table in ['hospital_results','measures','hospitals']: con.execute(f'DELETE FROM {table}')
            for table, cols in COLS.items():
                sql = f"INSERT INTO {table} ({','.join(cols)}) VALUES ({','.join('?' for _ in cols)})"
                con.executemany(sql,[tuple(r[k] for k in cols) for r in fresh[table]])
            if con.execute('PRAGMA foreign_key_check').fetchall(): raise ValueError('Foreign key validation failed')
        con.commit()
        (folder/'report.json').write_text(json.dumps(report,indent=2))
        print(json.dumps(report,indent=2))
        print('No changes applied.' if args.check or not changed else 'Database updated successfully.')
        print('Report:',folder/'report.json')
    except Exception:
        con.rollback(); raise
    finally: con.close()

if __name__ == '__main__':
    try: main()
    except Exception as exc:
        print(f'FAILED (database transaction rolled back): {exc}',file=sys.stderr);sys.exit(1)
