from pathlib import Path
import json,hashlib
r=Path(__file__).resolve().parent
m=json.loads((r/'UPDATE-MANIFEST.json').read_text())
for n,want in m.items():
 p=(r/n).resolve()
 assert p.is_relative_to(r)and p.is_file(),n
 assert hashlib.sha256(p.read_bytes()).hexdigest()==want,n
s=json.loads((r/'evidence/BRANCH-QUALIFICATION.json').read_text())
assert s['metrics_parity_passed']and s['declared_imports_passed']and not s['production_approved']
print('PASS:',len(m),'metrics update files; technical review only')
