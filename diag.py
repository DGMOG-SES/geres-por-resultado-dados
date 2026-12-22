import subprocess, re, collections, os
B="ftp://ftp.datasus.gov.br/dissemin/publicos/"
def curl(u,o=None):
    a=["curl","-sS","--disable-epsv","--retry","4","--retry-delay","8","--connect-timeout","60",u]+(["-o",o] if o else [])
    r=subprocess.run(a,capture_output=True)
    if r.returncode: print("ERRO",u,r.stderr.decode()[:200])
    return r.stdout.decode("latin1")
def ls(p,rx=None):
    t=[l for l in curl(B+p).splitlines() if not rx or re.search(rx,l,re.I)]
    print("\n##",p,len(t)); print("\n".join(t[-25:])); return [l.split()[-1] for l in t]
ls("SIHSUS/200801_/Dados/",r"RDPE2[56]")
ls("SIM/"); ls("SIM/CID10/"); ls("SIM/PRELIM/")
ls("SIM/CID10/DORES/",r"(DOPE|DOBR)20(2\d)"); ls("SIM/PRELIM/DORES/",r"(DOPE|DOBR)20"); ls("SIM/CID10/DOFET/",r"(INF|MAT|EXT)2\d")
ls("SINASC/"); ls("SINASC/1996_/Dados/DNRES/",r"(DNPE|DNBR)202"); ls("SINASC/PRELIM/DNRES/",r"(DNPE|DNBR)"); ls("SINASC/PRELIM/")
ls("SINAN/"); ls("SINAN/DADOS/")
rx=r"(SIFC|SIFG|HANS|TUBE|VIOL)[A-Z]*2\d\."
ls("SINAN/DADOS/FINAIS/",rx); ls("SINAN/DADOS/PRELIM/",rx)
