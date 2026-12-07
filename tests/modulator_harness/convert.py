# Convert a PSCAD Fortran script segment into a fixed-form
# Fortran subroutine for offline testing.
# usage: convert.py script.f out.f SUBNAME [NAME=VALUE ...]
import sys, re
src, out, sub = sys.argv[1], sys.argv[2], sys.argv[3]
over = dict(a.split('=', 1) for a in sys.argv[4:])
decl, body = [], []
for line in open(src).read().split('\n'):
    m = re.match(r'\s*#LOCAL\s+(INTEGER|REAL)\s+(\w+)\s*(\d+)?\s*(\d+)?\s*$', line)
    if m:
        t, n, d1, d2 = m.groups()
        dims = ','.join(d for d in (d1, d2) if d)
        decl.append('      %s %s%s' % (t, n, '(%s)' % dims if dims else ''))
        continue
    if line.strip().startswith('#'):
        raise SystemExit('unknown directive: ' + line)
    s = line.strip()
    if not s.startswith('!'):
        for k, v in over.items():
            mm = re.match(r'^(\s*)%s\s*=\s*\S+\s*$' % re.escape(k), line)
            if mm:
                line = '%s%s = %s' % (mm.group(1), k, v)
                over[k] = None
                over[k] = v
                print('override', k, '=', v)
    line = re.sub(r'\$(\w+)', r'P_\1', line)
    body.append(('      ' + line) if line.strip() else '')
w = open(out, 'w')
w.write('      SUBROUTINE %s()\n      USE PSENV\n      IMPLICIT NONE\n' % sub)
w.write('\n'.join(decl) + '\n')
w.write('\n'.join(body) + '\n')
w.write('      RETURN\n      END\n')
