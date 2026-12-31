"""Download a listed monthly CSV through the publisher's standard form."""
import urllib.request as u, urllib.parse as p, http.cookiejar, re,sys,pathlib
base='https://suncorcems.sensible-edp.com'
op=u.build_opener(u.HTTPCookieProcessor(http.cookiejar.CookieJar()))
page=op.open(base+'/Historical',timeout=45).read().decode()
forms=re.findall(r'<form[^>]*action="/File/Download">(.*?)</form>',page,re.S)
form=next(f for f in forms if sys.argv[1] in f)
data=dict(re.findall(r'name="([^"]+)"[^>]*value="([^"]+)"',form))
r=op.open(u.Request(base+'/File/Download',p.urlencode(data).encode(),{'Referer':base+'/Historical'}),timeout=60)
b=r.read()
if len(b)<100 or b'<' in b[:40] or b',' not in b[:2000]: raise ValueError('No CSV returned')
pathlib.Path(pathlib.Path(data['blob']).name).write_bytes(b)
