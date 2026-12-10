#!/usr/bin/env python3
# Replace a foreign install prefix baked into an env with the env's own prefix.
# Binary files get a null-padded replacement (same as conda's binary mode),
# text files a plain replacement. Prints the Mach-O files that changed.
import os
import re
import sys

env, old = sys.argv[1], sys.argv[2]
new = env.rstrip('/')
old_b, new_b = old.encode(), new.encode()
if len(new_b) > len(old_b):
  sys.exit('new prefix longer than old, binary padding impossible')

pat = re.compile(re.escape(old_b) + b'([^\0]*?)\0')

def bin_repl(m):
  n = m.group().count(old_b)
  body = m.group().replace(old_b, new_b)
  return body[:-1] + b'\0' * (n * (len(old_b) - len(new_b))) + b'\0'

macho_magic = {b'\xcf\xfa\xed\xfe', b'\xce\xfa\xed\xfe', b'\xca\xfe\xba\xbe'}
num_text = num_bin = 0
for root, dirs, files in os.walk(env):
  if os.path.relpath(root, env).startswith('conda-meta'):
    continue
  for f in files:
    p = os.path.join(root, f)
    if os.path.islink(p) or not os.path.isfile(p):
      continue
    with open(p, 'rb') as fh:
      data = fh.read()
    if old_b not in data:
      continue
    if b'\0' in data:
      out = pat.sub(bin_repl, data)
      if len(out) != len(data):
        sys.exit('size changed: ' + p)
      num_bin += 1
    else:
      out = data.replace(old_b, new_b)
      num_text += 1
    st = os.stat(p)
    with open(p, 'wb') as fh:
      fh.write(out)
    os.chmod(p, st.st_mode)
    if data[:4] in macho_magic:
      print(p)
print('text', num_text, 'binary', num_bin, file=sys.stderr)
