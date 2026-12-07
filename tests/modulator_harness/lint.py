import sys, re
p = sys.argv[1]
src = open(p, 'rb').read()
bad = 0
try:
    txt = src.decode('ascii')
except UnicodeDecodeError as e:
    print('NON-ASCII', e); bad += 1
    txt = src.decode('utf-8', 'replace')
allowed_comment = set("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 :,.=-+<>()/_!")
for i, line in enumerate(txt.split('\n'), 1):
    if '\t' in line: print(i, 'TAB'); bad += 1
    if len(line) > 66: print(i, 'LEN', len(line)); bad += 1
    s = line.strip()
    if s.endswith('&') or s.startswith('&'): print(i, 'CONTINUATION'); bad += 1
    if s.startswith('!'):
        if '$' in s: print(i, 'DOLLAR IN COMMENT'); bad += 1
        extra = set(s) - allowed_comment
        if extra: print(i, 'COMMENT CHARS', extra); bad += 1
    elif '!' in s:
        print(i, 'INLINE COMMENT'); bad += 1
print('max len', max(len(l) for l in txt.split('\n')), 'issues', bad)
ports = sorted(set(re.findall(r'\$(\w+)', txt)))
print('ports:', ports)
