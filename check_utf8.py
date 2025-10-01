# check_utf8.py
import os

exts = ('.hs', '.lhs', '.cabal', '.yaml', '.yml', '.txt', '.md', '.sql')
bad = []
for root, dirs, files in os.walk('.'):
    for f in files:
        if f.lower().endswith(exts):
            path = os.path.join(root, f)
            try:
                with open(path, 'r', encoding='utf-8') as fh:
                    fh.read()
            except UnicodeDecodeError:
                bad.append(path)

if not bad:
    print("All checked files are valid UTF-8.")
else:
    print("Files that are NOT valid UTF-8:")
    for p in bad:
        print(p)
