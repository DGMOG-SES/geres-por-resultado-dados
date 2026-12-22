import subprocess,re,time
M="https://datasus-ftp-mirror.nyc3.digitaloceanspaces.com/"
t0=time.time()
def get(p,o,mt=300): 
    r=subprocess.run(["curl","-sSfL","--max-time",str(mt),"-o",o,M+p],capture_output=True); return r.stderr.decode()[-150:]
print(get("rclone_datasus_full_path.txt","l.txt"))
L=[x.strip() for x in open("l.txt",encoding="latin1")]; print(len(L),L[:3])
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
