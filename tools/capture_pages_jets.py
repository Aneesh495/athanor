"""Capture exact native finite-jet receipts and verify independent rational identities."""
from fractions import Fraction
import json, math, pathlib, subprocess, sys, tempfile
ROOT=pathlib.Path(__file__).resolve().parents[1]
def mul(a,b,n):
    return [sum((a[i]*b[k-i] for i in range(k+1) if i<len(a) and k-i<len(b)),Fraction(0)) for k in range(n+1)]
def compose(a,b,n):
    acc=[Fraction(0)]*(n+1)
    power=[Fraction(1)]+[Fraction(0)]*n
    for coefficient in a:
        acc=[x+coefficient*y for x,y in zip(acc,power)]
        power=mul(power,b,n)
    return acc
def main():
    source, output=sys.argv[1:]
    fixtures=[]
    with tempfile.TemporaryDirectory() as tmp:
        for name in ("revert8","revert32","pade2","pade16"):
            receipt=subprocess.run(["sbcl","--script",str(ROOT/"tools/pages_jet_fixture.lisp"),name],cwd=tmp,check=True,capture_output=True,text=True,timeout=40)
            assert not receipt.stderr, receipt.stderr
            p=pathlib.Path(tmp)/"receipt.txt"; p.write_text(receipt.stdout)
            verified=subprocess.run(["sbcl","--script",str(ROOT/"math/jet-cli.lisp"),"verify",str(p)],cwd=tmp,check=True,capture_output=True,text=True,timeout=40)
            lines=receipt.stdout.splitlines()
            assert lines[0]=="ATHANOR-FINITE-JET 1" and lines[1] in ("REVERSION","PADE")
            n=int(lines[2].split()[0]); source_coeff=[Fraction(x) for x in lines[3].split()]
            assert len(source_coeff)==n+1
            first=[Fraction(x) for x in lines[4].split()]
            if lines[1]=="REVERSION":
                assert n in (8,32) and len(first)==n+1
                target=[Fraction(0),Fraction(1)]+[Fraction(0)]*(n-1)
                assert compose(source_coeff,first,n)==target and compose(first,source_coeff,n)==target
                residual=[x-y for x,y in zip(compose(source_coeff,first,n),target)]
                second=[]
            else:
                _,pdeg,qdeg=map(int,lines[2].split())
                second=[Fraction(x) for x in lines[5].split()]
                assert len(first)==pdeg+1 and len(second)==qdeg+1 and second[0]==1
                residual=[x-(first[i] if i<len(first) else 0) for i,x in enumerate(mul(source_coeff,second,n))]
                assert not any(residual)
            assert verified.stdout.strip()=="verified finite "+lines[1]+" receipt"
            fixtures.append({"id":name,"type":lines[1],"order":n,"inputs":[str(x) for x in source_coeff],
                             "first":[str(x) for x in first],"second":[str(x) for x in second],
                             "residual":[str(x) for x in residual],"receipt":receipt.stdout})
    pathlib.Path(output).write_text(json.dumps({"schema":"athanor-jet-pages-v1","source":source,"fixtures":fixtures},indent=2,sort_keys=True)+"\n")
if __name__=="__main__":main()
