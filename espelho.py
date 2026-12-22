import subprocess,re,time
M="https://datasus-ftp-mirror.nyc3.digitaloceanspaces.com/"
t0=time.time()
def get(p,o,mt=300): 
    r=subprocess.run(["curl","-sSfL","--max-time",str(mt),"-o",o,M+p],capture_output=True); return r.stderr.decode()[-150:]
L=[]
import urllib.request,urllib.parse
def lista(pre):
    out=[];tok=None
    while True:
        u=M+"?list-type=2&max-keys=1000&prefix="+urllib.parse.quote(pre)+("&continuation-token="+urllib.parse.quote(tok) if tok else "")
        try: x=urllib.request.urlopen(u,timeout=40).read().decode()
        except Exception as e: print("lista",pre,e); break
        out+=re.findall(r"<Key>([^<]*)</Key><LastModified>([^<]*)",x)
        m=re.search(r"<NextContinuationToken>([^<]*)",x)
        if not m: break
        tok=m.group(1)
    return out
for p in ("SIM/","SINASC/","SINAN/","SIHSUS/200801_/Dados/RDPE2"):
    o=lista(p); print(p,len(o)); D=dict(o); L+=list(D)
subprocess.run("curl -sIL '%srclone_datasus_full_path.txt' | head -20; curl -sIL https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/rclone_datasus_full_path.txt | head -20; curl -sI %sSIM/CID10/DORES/DOPE2022.dbc | head"%(M,M),shell=True)
for rx in (r"RDPE2[56]\d\d",r"SIM/.*DOPE20[2]\d",r"SIM/.*DO(MAT|INF)\w*2\d",r"SINASC/.*DNPE202\d",r"SINAN/.*(SIFC|SIFG|HANS|TUBE|VIOL)\w*2\d\."):
    print("\n##",rx); print("\n".join(x for x in L if re.search(rx,x,re.I)))
src=open("diag.py").read()
corpo=src[src.index("from pyreaddbc"):src.index("def pick")]
exec(corpo)
import collections
from concurrent.futures import ThreadPoolExecutor as T
def pick(rx):
    c=sorted((x for x in L if re.search(rx,x,re.I)),key=lambda x:re.sub(r"\D","",x.split("/")[-1])[-2:]); return c[-1] if c else None
alvo=[pick(r"SINAN/.*/"+x+r"\w*2\d\.dbc") for x in("SIFC","SIFG","HANS","TUBE","VIOL")]+[pick(r"DOMAT2\d\.dbc"),pick(r"DOPE202\d\.dbc"),pick(r"DNPE202\d\.dbc")]
def curl(p,o=None,mt=300): return "",get(p,o,mt)
exec(src[src.index("def baixar"):])
