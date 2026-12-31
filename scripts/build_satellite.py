"""Capture NASA FIRMS public 7-day files; keep Denver-area detections only.
No access key is required for these published files. This is an explicit refresh,
not a background polling service. Missing overpasses/cloud cover are not zeros.
"""
import csv, io, json, hashlib, urllib.request, datetime, pathlib
from concurrent.futures import ThreadPoolExecutor
ROOT=pathlib.Path(__file__).resolve().parents[1]
base='https://firms.modaps.eosdis.nasa.gov'
listing=json.load(urllib.request.urlopen(base+'/api/active_fire_files/all?format=json',timeout=45))['csv']
products=['noaa20','noaa21','landsat']
fields=['latitude','longitude','acq_date','acq_time','satellite','instrument','confidence','version','bright_ti4','bright_ti5','frp','scan','track','daynight','product','source_url']
def fetch(product):
    path=next(x for x in listing[product]['USA (Conterminous) and Hawaii'] if '_7d.csv' in x)
    url=base+path; raw=urllib.request.urlopen(url,timeout=60).read()
    rows=list(csv.DictReader(io.StringIO(raw.decode('utf-8-sig'))))
    assert rows and {'latitude','longitude','acq_date','acq_time'}.issubset(rows[0])
    kept=[]
    for r in rows:
        if 39.5<=float(r['latitude'])<=40.1 and -105.25<=float(r['longitude'])<=-104.5:
            r.update(product=product,source_url=url);kept.append({k:r.get(k,'') for k in fields})
    dates=[r['acq_date'] for r in rows]
    return kept,dict(product=product,source_url=url,retrieved_utc=datetime.datetime.now(datetime.timezone.utc).isoformat(),sha256=hashlib.sha256(raw).hexdigest(),source_first=min(dates),source_last=max(dates),source_rows=len(rows),denver_bbox_rows=len(kept),bounds='39.5..40.1 N; -105.25..-104.5 E')
results=list(ThreadPoolExecutor(3).map(fetch,products))
for name,rows,cols in [('satellite_detections.csv',sum([x[0] for x in results],[]),fields),('satellite_sources.csv',[x[1] for x in results],list(results[0][1]))]:
    with (ROOT/'data'/name).open('w') as f:
        w=csv.DictWriter(f,fieldnames=cols);w.writeheader();w.writerows(rows)
print([(x[1]['product'],x[1]['source_first'],x[1]['source_last'],len(x[0])) for x in results])
