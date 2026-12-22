import subprocess, re, collections, time
from concurrent.futures import ThreadPoolExecutor as T
B="ftp://ftp.datasus.gov.br/dissemin/publicos/"
t0=time.time()
def curl(p,o=None,mt=60):
    a=["curl","-sS","--disable-epsv","--retry","2","--retry-delay","3","--connect-timeout","20","--max-time",str(mt),B+p]+(["-o",o] if o else [])
    r=subprocess.run(a,capture_output=True)
    return r.stdout.decode("latin1"), r.stderr.decode()[-200:] if r.returncode else ""
def ls(x):
    p,rx=x; s,e=curl(p); return p,rx,[l.strip() for l in s.splitlines() if re.search(rx,l,re.I)],e
Y=r"20(19|2\d)\."; rx=r"(SIFC|SIFG|HANS|TUBE|VIOL)[A-Z]*2\d\."
D=[("SIHSUS/200801_/Dados/",r"RDPE2[56]"),("SIM/","."),("SIM/CID10/","."),("SIM/PRELIM/","."),("SIM/CID10/DORES/",r"DOPE"+Y),("SIM/PRELIM/DORES/",r"DO(PE|BR)"),("SIM/CID10/DOFET/",r"DO(INF|MAT)2\d"),("SIM/PRELIM/DOFET/","."),
("SINASC/","."),("SINASC/1996_/Dados/DNRES/",r"DNPE"+Y),("SINASC/PRELIM/","."),("SINASC/PRELIM/DNRES/",r"DN(PE|BR)"),("SINAN/","."),("SINAN/DADOS/","."),("SINAN/DADOS/FINAIS/",rx),("SINAN/DADOS/PRELIM/",rx)]
with T(4) as ex: R=list(ex.map(ls,D))
F={}
for p,_,l,e in R:
    print("\n##",p,len(l),e); print("\n".join(l[-30:]),flush=True)
    F[p]=[x.split()[-1] for x in l]
print("t",time.time()-t0,flush=True)
from pyreaddbc import dbc2dbf
from dbfread import DBF
def pick(p,pre):
    c=sorted(f for f in F[p] if f.upper().startswith(pre)); return p+c[-1] if c else None
alvo=[pick("SINAN/DADOS/PRELIM/",x) or pick("SINAN/DADOS/FINAIS/",x) for x in("SIFC","SIFG","HANS","TUBE","VIOL")]+[pick("SIM/CID10/DOFET/","DOMAT"),pick("SIM/PRELIM/DORES/","DOPE") or pick("SIM/CID10/DORES/","DOPE"),pick("SINASC/PRELIM/DNRES/","DNPE") or pick("SINASC/1996_/Dados/DNRES/","DNPE")]
def baixar(p):
    if not p: return p,"-"
    o=p.split("/")[-1]; s,e=curl(p,o,400); return p,e
with T(4) as ex: L=list(ex.map(baixar,alvo))
for p,e in L:
    print("\n====",p,e,round(time.time()-t0))
    if not p or e: continue
    o=p.split("/")[-1]; d=o.lower()+".dbf"
    try: dbc2dbf(o,d); t=DBF(d,encoding="latin1",raw=True,ignore_missing_memofile=True)
    except Exception as x: print("ERRO",x); continue
    print(len(t),t.field_names)
    C=collections.defaultdict(collections.Counter)
    cat=[c for c in t.field_names if re.search(r"^(TP_NOT|TIPOBITO|ID_AGRAVO|CS_RACA|EVOLU|TPEVID|DIAG|MODO|CLASS|TRATAMENTO|SITUA|FORMA|BACIL|CULTURA|TESTE|CONSULTAS|TPALTA|TIPO|OBITO|TPMORTE|ENTRADA|NU_ANO|CS_ESCOL|.*FINAL|.*CONFIRM|.*EVID)",c)]
    num=[c for c in t.field_names if re.search("CONT|COMU|MUNI|MN_",c)]
    n=0
    for r in t:
        n+=1
        for c in cat: C[c][r[c].strip()]+=1
        if n>60000: break
    for c in cat: print("  ",c,C[c].most_common(12) if len(C[c])<200 else "(muitos valores)")
    print("   campos de contato/município:",num,flush=True)
print("t",time.time()-t0)
