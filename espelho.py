import subprocess,collections
from pyreaddbc import dbc2dbf
from dbfread import DBF
M="https://datasus-ftp-mirror.nyc3.digitaloceanspaces.com/SIM/"
for p in ("CID10/DOFET/DOMAT24","CID10/DOFET/DOMAT25","PRELIM/DOFET/DOMAT26","CID10/DOFET/DOINF24","CID10/DOFET/DOINF25","PRELIM/DOFET/DOINF26"):
    o=p.split("/")[-1]; subprocess.run(["curl","-sSfL","-o",o+".dbc",M+p+".dbc"],check=True); dbc2dbf(o+".dbc",o+".dbf")
    n=0;m=collections.Counter()
    for r in DBF(o+".dbf",encoding="latin1",raw=True):
        if r["CODMUNRES"].strip()[:2]==b"26": n+=1; m[r["DTOBITO"].strip()[2:4].decode()]+=1
    print("CHECK",o,n,sorted(m.items()))
