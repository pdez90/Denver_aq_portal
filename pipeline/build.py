"""Run from project root. Rebuild the historical release or fetch a new snapshot."""
import csv, json, hashlib, re, sys, zipfile, io, statistics, math
from datetime import datetime, timezone
from pathlib import Path
from urllib.request import urlopen
import subprocess, xml.etree.ElementTree as ET
import openpyxl
raw=Path('raw')
raw.mkdir(exist_ok=True)
out=Path('portal/data')
out.mkdir(parents=True, exist_ok=True)
sources={
'love.json':'https://denver.lovemyair.com/Data/GetSiteList?selectedPartners=bdd2be0c-a32d-49bd-b33d-40d7309e3886&selectedIT=2,3,1&projectId=58fa4f58-c406-4e85-8120-a9c28b6c4867',
'ccnd.xlsx':'https://www.ccnd-air.com/lib/files/CCND%20Q1%202026%20Data.xlsx',
'cdphe.xlsx':'https://www.colorado.gov/airquality/air_toxics_repo.aspx?action=open&file=ADCO_AQDxLite_annualfile_2025_v3.xlsx'}
for day in range(4,11):
 d=f'202508{day:02}'
 sources[d+'.kml']='https://satepsanone.nesdis.noaa.gov/pub/FIRE/web/HMS/Smoke_Polygons/KML/2025/08/hms_smoke'+d+'.kml'
for year in range(2023,2026):
 name=f'daily_aqi_by_county_{year}.zip'
 sources[name]='https://aqs.epa.gov/aqsweb/airdata/'+name
if '--fetch' in sys.argv:
 for name,url in sources.items():
  if not (raw/name).exists():
   (raw/name).write_bytes(urlopen(url,timeout=180).read())
 for plant in ['1_3','2']:
  key='CSV_Plant'+plant+'_Monthly_2026_02'
  if not list(raw.glob(key+'*.csv')):
   subprocess.run([sys.executable,'fetch_cems.py',key],check=True)
   next(Path('.').glob(key+'*.csv')).rename(raw/next(Path('.').glob(key+'*.csv')).name)
files=sorted(raw.glob('CSV_Plant*_Monthly_2026_02*.csv'))
assert len(files)==2
for f in files:sources[f.name]='https://suncorcems.sensible-edp.com/Historical'
def save(name,header,rows):
 with (out/(name+'.csv')).open('w',newline='') as stream:
  w=csv.writer(stream);w.writerow(header.split());w.writerows(rows)
with open("capture.csv") as stream:
 frozen={r["sha256"]:r["retrieved_utc"] for r in csv.DictReader(stream)}
provenance=[]
for k,url in sources.items():
 f=raw/k
 digest=hashlib.sha256(f.read_bytes()).hexdigest()
 when=frozen.get(digest,datetime.fromtimestamp(f.stat().st_mtime,timezone.utc).isoformat())
 provenance.append([k,when,digest,url])
save("sources","file retrieved_utc sha256 url",provenance)
sites=[]
stamp=datetime.fromisoformat(provenance[0][1])
for s in json.loads((raw/'love.json').read_bytes()):
 for p in s['parameters']:
  if p['parameterName']!='PM2.5':continue
  assert p['units']=='AQI'
  v=p['currentData'];a=v['numericValue']
  age=(stamp-datetime.fromisoformat(re.sub(r'\.(\d+)(?=[+-]\d{2}:\d{2}$)', lambda m: '.' + m[1].ljust(6, '0')[:6], p['lastUpdate'].replace('Z', '+00:00')))).total_seconds()/3600
  flags=[label for label,b in [('offline',p['parameterStatusItemName']=='Offline'),('maintenance',s['isMaintenanceMode']),('stale',v['isReadingStale']),('fault',v['sensorFault']),('invalid',a is None or a<0),('check time',not 0<=age<=3)] if b]
  sites.append([s['siteName'],s['lat'],s['long'],p['lastUpdate'],None if flags else a,', '.join(flags) or 'usable',s['siteId']])
assert sites and len(set(r[-1] for r in sites))==len(sites)
save('schools','site lat lon updated_utc AQI status id',sites)
def sheet(book,name):
 return openpyxl.load_workbook(raw/book,read_only=True,data_only=True)[name].values
voc=sheet('cdphe.xlsx','VOCs_data')
hdr=next(voc)
assert hdr[6]=='parameter_name'
save('benzene','date duration_seconds ppbv qc qualifiers detection_limit',[[r[1],r[5],r[7],r[9],r[10],r[11]] for r in voc if r[6]=='Benzene' and r[8]=='ppbv'])
def number(v):
 return isinstance(v,(float,int)) and math.isfinite(v)
for name,tab in [('h2s','H2S-1hr'),('pm','PM2.5-1hr')]:
 rows=sheet('ccnd.xlsx',tab)
 ids=next(rows)[2:8]
 assert ids==('CM1','CM2','CM6','CM7','CM8','CM10')
 series={}
 for r in rows:
  t=r[1]
  if not isinstance(t,datetime) or t.minute or t.second or t.year!=2026 or t.month>3:continue
  assert t not in series
  series[t]=[x if number(x) else None for x in r[2:8]]
 assert len(series)==2159,len(series)
 save(name,'local_time '+' '.join(ids),[[t,*v] for t,v in sorted(series.items())])
 if name=='h2s':h2s=series
stack={};inventory={}
for f in files:
 with f.open(encoding='utf-8-sig') as stream:
  for r in csv.DictReader(stream):
   k=(f.name,r['TagName'],r['AggName'],r['EngUnit'],r['Quality'])
   inventory[k]=inventory.get(k,0)+1
   if k[1:4]==('H25_SO2_E','1 Hour Calc','lb'):
    t=datetime.fromisoformat(r['Timestamp'])
    assert t not in stack
    stack[t]=float(r['Value']) if r['Quality']=='Good' and not r['DataSub'].strip() else None
assert len(stack)==744
save('tags','file tag interval unit quality records',[list(k)+[v] for k,v in sorted(inventory.items())])
save('stack','source_time SO2_lb',sorted(stack.items()))
aq=[]
for f in sorted(raw.glob('daily_aqi*.zip')):
 with zipfile.ZipFile(f) as z:
  for r in csv.DictReader(io.TextIOWrapper(z.open(z.namelist()[0]))):
   if (r['State Code'],r['County Code'])==('08','031'):
    aq.append([r[k] for k in ['Date','AQI','Defining Parameter','Defining Site','Number of Sites Reporting']])
assert len(aq)==len(set(r[0] for r in aq))
save('county','date AQI driver site reporting',sorted(aq))
def inside(ring,x=-104.987625,y=39.751184):
 pts=[tuple(map(float,c.split(',')[:2])) for c in ring.text.split()]
 assert pts[0]==pts[-1]
 return sum((b>y)!=(d>y) and x<(c-a)*(y-b)/(d-b)+a for (a,b),(c,d) in zip(pts,pts[1:]))%2
smoke=[]
for f in sorted(raw.glob('*.kml')):
 hits=set()
 for mark in ET.parse(f).findall('.//{*}Placemark'):
  for poly in mark.findall('.//{*}Polygon'):
   if inside(poly.find('.//{*}outerBoundaryIs//{*}coordinates')) and not any(inside(h) for h in poly.findall('.//{*}innerBoundaryIs//{*}coordinates')):
    hits.add(re.search('Density: (\\w+)',mark.findtext('{*}description'))[1])
 date=datetime.strptime(f.stem,'%Y%m%d').date().isoformat()
 smoke.append([date,', '.join(sorted(hits)) or 'No overlap',*next(r[1:3] for r in aq if r[0]==date)])
save('smoke','map_date overhead_density county_AQI driver',smoke)
